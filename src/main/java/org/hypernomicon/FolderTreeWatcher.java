/*
 * Copyright 2015-2026 Jason Winning
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 */

package org.hypernomicon;

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.FolderTreeWatcher.WatcherEvent.WatcherEventKind.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.HyperDB.HDB_MessageType.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.view.tabs.HyperTab.TabEnum.*;

import java.io.IOException;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;
import java.util.function.Supplier;
import java.util.stream.Collectors;

import static java.nio.file.StandardWatchEventKinds.*;

import org.hypernomicon.HyperTask.HyperThread;
import org.hypernomicon.PathInfo.FileKind;
import org.hypernomicon.fileManager.FileManager;
import org.hypernomicon.fts.IndexEvent;
import org.hypernomicon.model.items.HyperPath;
import org.hypernomicon.model.records.*;
import org.hypernomicon.util.file.*;
import org.hypernomicon.util.file.deletion.FileDeletion;
import org.hypernomicon.view.MainCtrlr.ShutDownMode;

import com.google.common.base.Suppliers;

import javafx.application.Platform;
import javafx.scene.control.Alert.AlertType;

//---------------------------------------------------------------------------

public class FolderTreeWatcher
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static volatile boolean consoleLogging;

  private volatile Consumer<FilePath> evictionHook;
  private volatile Consumer<IndexEvent> generalEventHook;

  public void setEvictionHook(Consumer<FilePath> evictionHook)           { this.evictionHook     = evictionHook; }
  public void setGeneralEventHook(Consumer<IndexEvent> generalEventHook) { this.generalEventHook = generalEventHook; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static final class WatcherEvent
  {
    enum WatcherEventKind { wekRename, wekDelete, wekCreate, wekModify }

    private final WatcherEventKind kind;
    private final PathInfo oldPathInfo, newPathInfo;

    private WatcherEvent(WatcherEventKind kind, PathInfo oldPathInfo, PathInfo newPathInfo)
    {
      this.kind = kind;
      this.oldPathInfo = oldPathInfo;
      this.newPathInfo = newPathInfo;
    }

    private boolean isDirectory()
    {
      return ((oldPathInfo != null) && oldPathInfo.isDirectory()) || ((newPathInfo != null) && newPathInfo.isDirectory());
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final class WatcherThread extends HyperThread
  {
    private enum RefreshNeeded { NONE, REFRESH, PRUNE_AND_REFRESH }

    private HDB_MessageType requestType;
    private boolean done = false, sentResponse = false;

    private final Set<FilePath> recentlyExternallyDeletedDirs = ConcurrentHashMap.newKeySet(),
                                pendingFileWarnings           = ConcurrentHashMap.newKeySet(),
                                pendingFolderWarnings         = ConcurrentHashMap.newKeySet();

    private volatile boolean fileWarningScheduled   = false,
                             folderWarningScheduled = false,
                             overflowDetected       = false;

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    private WatcherThread()
    {
      super("FolderTreeWatcher");
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    private void clearKeyQueue()
    {
      while (watcher.poll() != null);
    }

    //---------------------------------------------------------------------------
    //---------------------------------------------------------------------------

    @Override public void run()
    {
      clearKeyQueue();

      try
      {
        registerTree(db.getRootPath());
      }
      catch (IOException e)
      {
        logThrowable(e);
        errorPopup("Unable to start watch service: " + getThrowableMessage(e));
        return;
      }

      if (consoleLogging)
        System.out.println("Watcher start");

      clearKeyQueue();

      while (done == false)
      {
        if (stopRequested)
        {
          stopRequested = false;
          return;
        }

        WatchKey watchKey = null;

        if (handleInterComputerMessage() == false)
        {
          try { watchKey = watcher.poll(FOLDER_TREE_WATCHER_POLL_TIME_MS, TimeUnit.MILLISECONDS); }
          catch (InterruptedException e1) { noOp(); }
        }

        List<WatcherEvent> eventList = null;
        Set<FilePath> overflowedDirs = null;

        if (watchKey != null)
          eventList = new ArrayList<>();

        while (watchKey != null)
        {
          List<WatcherEvent> shortList = new ArrayList<>();

          for (final WatchEvent<?> event : watchKey.pollEvents())
          {
            if (event.kind() == OVERFLOW)
            {
              overflowDetected = true;

              if (fileWarningScheduled == false)
              {
                fileWarningScheduled = true;
                runOutsideFXThread(2500, () -> showDeletionWarnings(false));
              }

              if (folderWarningScheduled == false)
              {
                folderWarningScheduled = true;
                runOutsideFXThread(2500, () -> showDeletionWarnings(true));
              }

              // Collect overflowed directory for post-batch re-scan

              HDT_Folder folder = watchKeyToDir.get(watchKey);
              FilePath dir = folder != null ? folder.filePath() : FilePath.of((Path) watchKey.watchable());

              if (dir != null)
              {
                if (overflowedDirs == null) overflowedDirs = new LinkedHashSet<>();
                overflowedDirs.add(dir);
              }

              continue;
            }

            @SuppressWarnings("unchecked")
            WatchEvent<Path> watchEvent = (WatchEvent<Path>) event;

            HDT_Folder folder = watchKeyToDir.get(watchKey);

            if (folder == null)
            {
              FilePath dirPath = FilePath.of((Path) watchKey.watchable());

              watchKeyToDir.put(watchKey, folder = HyperPath.existingFolderRecordAtExactly(dirPath));

              if (folder == null)
              {
                // Still no record: this key's directory is in the gap between
                // registerTree's walk and its FX-thread record-creation batch, so
                // the event is dropped below (there is no record to key it to).
                // Losing a file event in that gap is tolerable (the gap is FX-queue
                // latency, and the overflow machinery exists because events are
                // lossy anyway), but dropping a subdirectory's create event would
                // leave its whole subtree unwatched until something else happened
                // to re-register it, so register it here.

                FilePath childPath = dirPath.resolve(FilePath.of(watchEvent.context()));

                if ((watchEvent.kind() == ENTRY_CREATE) && childPath.isDirectory())
                {
                  try { registerTree(childPath); }
                  catch (IOException e) { logThrowable(e); }
                }
              }
            }

            if ((folder != null) && (folder.getID() > 0))
            {
              FilePath parentPath = folder.isConnectedToRoot() ? folder.filePath() : FilePath.of((Path) watchKey.watchable()),
                       filePath = parentPath.resolve(FilePath.of(watchEvent.context()));  // This is what actually changed

              // Inter-computer files (the lock file and the request and response message files) and
              // temporary files are never associated with database records; skip them to avoid
              // unnecessary FileManager refreshes. The message files are handled directly by
              // handleInterComputerMessage().

              if (db.isInterComputerFile(filePath) || FilePath.isTemporaryFile(filePath.getNameOnly().toString()))
                continue;

              PathInfo newPathInfo = new PathInfo(filePath);
              WatcherEvent watcherEvent = null;

              if      (watchEvent.kind() == ENTRY_CREATE) watcherEvent = new WatcherEvent(wekCreate, null,        newPathInfo);
              else if (watchEvent.kind() == ENTRY_DELETE) watcherEvent = new WatcherEvent(wekDelete, newPathInfo, null       );
              else if (watchEvent.kind() == ENTRY_MODIFY) watcherEvent = new WatcherEvent(wekModify, newPathInfo, newPathInfo);

              if (watcherEvent != null)
                shortList.add(watcherEvent);
            }
          }

          int deleteNdx = -1, createNdx = -1;
          for (int ndx = 0; ndx < shortList.size(); ndx++)
          {
            WatcherEvent watcherEvent = shortList.get(ndx);

            if      (watcherEvent.kind == wekDelete) deleteNdx = ndx;
            else if (watcherEvent.kind == wekCreate) createNdx = ndx;
          }

          if ((deleteNdx >= 0) && (createNdx >= 0))
          {
            PathInfo oldPathInfo = shortList.get(deleteNdx).oldPathInfo,
                     newPathInfo = shortList.get(createNdx).newPathInfo;

            if (oldPathInfo.getParentFolder() == newPathInfo.getParentFolder())
            {
              shortList.add(new WatcherEvent(wekRename, oldPathInfo, newPathInfo));
              WatcherEvent watcherEvent = shortList.get(createNdx);
              shortList.remove(deleteNdx);
              shortList.remove(watcherEvent);
            }
          }

          eventList.addAll(shortList);

          watchKey.reset();

          watchKey = watcher.poll();
        }

        if (eventList != null)
        {
          try
          {
            processEventList(eventList);
          }
          catch (IOException e)
          {
            errorPopup("Unable to process watcher event list: " + getThrowableMessage(e));
          }
        }

        if (overflowedDirs != null)
          reconcileAfterOverflow(overflowedDirs);
      }
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    private void doImport(FilePath filePath)
    {
      // Checked when the request runs on the FX thread, not when it is made: a new file usually
      // leads here twice at about the same time, from two threads (the size poll its create event
      // starts, and the watcher thread handling its modify event), and only on the FX thread is the
      // check free of races. It comes before the call to importWorkFile, which refuses on the same
      // grounds, because a refusal there looks like a cancelled import, and a file turned away while
      // something else is open has to stay in recentlyCreated so that its next modify event can
      // offer it again.

      Platform.runLater(() ->
      {
        if (ui.isIdle() == false) return;

        ui.importWorkFile(null, filePath, true);
        recentlyCreated.get().remove(filePath);
      });
    }

    //---------------------------------------------------------------------------
    //---------------------------------------------------------------------------

    private void showDeletionWarnings(boolean isAboutFoldersNotFiles)
    {
      // Wait until deletion events stop arriving (debounce), with a 60-second cap

      long deadline = System.currentTimeMillis() + 60_000;
      int previousSize;

      Set<FilePath> pendingWarnings = isAboutFoldersNotFiles ? pendingFolderWarnings : pendingFileWarnings;
      String        noun            = isAboutFoldersNotFiles ? "folder"              : "file";

      do
      {
        previousSize = pendingWarnings.size();
        sleepForMillis(1500);
      }
      while ((pendingWarnings.size() > previousSize) && (System.currentTimeMillis() < deadline));

      if (isAboutFoldersNotFiles) folderWarningScheduled = false;
      else                        fileWarningScheduled   = false;

      List<FilePath> confirmed = new ArrayList<>(),
                     snapshot  = new ArrayList<>(pendingWarnings);

      snapshot.forEach(pendingWarnings::remove);

      for (FilePath filePath : snapshot)
        if (filePath.exists() == false)
        {
          // For files, suppress warnings when a folder containing the file was recently deleted externally.
          // For folders, suppress children when an ancestor is already in the confirmed list.

          if ((isAboutFoldersNotFiles ? confirmed : recentlyExternallyDeletedDirs).stream().noneMatch(ancestor -> ancestor.contains(filePath)))
            confirmed.add(filePath);
        }

      boolean hadOverflow = overflowDetected;

      if (isAboutFoldersNotFiles == false)
        overflowDetected = false;

      if ((confirmed.size() == 1) && (hadOverflow == false))
      {
        warningPopup("A " + noun + " that is in use by the database, \"" + confirmed.getFirst().toDbRelativeStr() +
                     "\", has been deleted or moved from outside the program. This may or may not cause a data integrity problem. " +
                     "Changes to database folders should be made using the " + appTitle + " File Manager instead.");
      }
      else if (confirmed.isEmpty() == false)
      {
        String title = (hadOverflow ? confirmed.size() + " or More" : String.valueOf(confirmed.size())) + ' ' + titleCase(noun) + (confirmed.size() == 1 ? "" : "s") + " Deleted or Moved";

        String headerText = "The following " + noun + (confirmed.size() == 1 ? " is" : "s are") + " in use by the database " +
                            "but " + (confirmed.size() == 1 ? "has" : "have") + " been deleted or moved from outside the program. " +
                            "This may or may not cause data integrity problems. " +
                            "Changes to database " + noun + "s should be made using the " + appTitle + " File Manager instead.";

        String msg = confirmed.stream().map(fp -> fp.toDbRelativeStr() + '\n').collect(Collectors.joining());

        runInFXThread(() -> longMessagePopup(title, AlertType.WARNING, headerText, msg));
      }
      else if (hadOverflow)
        warningPopup(titleCase(noun) + "s in the database folder may have been deleted or moved from outside the program. " +
                     "Changes to database " + noun + "s should be made using the " + appTitle + " File Manager instead.");
    }

    //---------------------------------------------------------------------------
    //---------------------------------------------------------------------------

    private void reconcileAfterOverflow(Set<FilePath> overflowedDirs)
    {
      if (consoleLogging)
        System.out.println("Overflow re-scan: " + overflowedDirs.size() + " director" +
                           (overflowedDirs.size() == 1 ? "y" : "ies"));

      for (FilePath dir : overflowedDirs)
      {
        if (dir.exists())
        {
          try
          {
            registerTree(dir);
          }
          catch (IOException e)
          {
            logThrowable(e);
          }
        }

        nullSwitch(generalEventHook, hook -> hook.accept(IndexEvent.overflow(dir)));
      }

      // Remove stale watch keys for directories that no longer exist
      // Note: it is not guaranteed that isValid() will be false once the directory no longer exists

      watchKeyToDir.entrySet().removeIf(e -> e.getKey().isValid() == false);

      FileManager.pruneAndRefresh(false);
    }

    //---------------------------------------------------------------------------
    //---------------------------------------------------------------------------

    /**
     * Handles a batch of events. A failure to register a new or renamed folder's tree does not stop
     * the rest of the batch, or the File Manager refresh it calls for: the first such failure is
     * thrown at the end, with any others added to it as suppressed exceptions.
     */
    private void processEventList(List<WatcherEvent> eventList) throws IOException
    {
      boolean bannerPrinted = false;
      RefreshNeeded refreshNeeded = RefreshNeeded.NONE;
      List<IOException> failures = new ArrayList<>();

      for (WatcherEvent watcherEvent : eventList)
      {
        PathInfo oldPathInfo = watcherEvent.oldPathInfo,
                 newPathInfo = watcherEvent.newPathInfo;
        FilePath newPath = nullSwitch(newPathInfo, null, PathInfo::getFilePath);

        switch (watcherEvent.kind)
        {
          case wekCreate:
          {
            if (watcherEvent.isDirectory())
              registerTree(newPath, failures);
            else if (((newPathInfo.getFileKind() == FileKind.fkFile) || (newPathInfo.getFileKind() == FileKind.fkUnknown)) &&
                     app.prefs.getBoolean(PrefKey.AUTO_IMPORT, true) &&
                     (newPathInfo.getParentFolder() == db.getUnenteredFolder()) &&
                     "pdf".equalsIgnoreCase(newPath.getExtensionOnly()))
            {
              recentlyCreated.get().add(newPath);

              runOutsideFXThread(() -> { for (int ndx = 0; ndx <= 10; ndx++)
              {
                long size = 0L;

                try { size = newPath.size(); }
                catch (NoSuchFileException e) { noOp(); }
                catch (IOException e)         { return; }

                if (size > 0L)
                {
                  doImport(newPath);
                  return;
                }

                sleepForMillis(500); // Sometimes the file is created empty and immediately filled with data
              }});
            }

            nullSwitch(generalEventHook, hook -> hook.accept(IndexEvent.create(newPath, watcherEvent.isDirectory())));

            if (refreshNeeded.ordinal() < RefreshNeeded.REFRESH.ordinal())
              refreshNeeded = RefreshNeeded.REFRESH;

            break;
          }

          case wekDelete:
          {
            HyperPath hyperPath = oldPathInfo.getHyperPath();

            if (hyperPath != null)
            {
              if (hyperPath.isInUse())
              {
                if (watcherEvent.isDirectory())
                {
                  FilePath deletedDir = oldPathInfo.getFilePath();
                  recentlyExternallyDeletedDirs.add(deletedDir);
                  runOutsideFXThread(10_000, () -> recentlyExternallyDeletedDirs.remove(deletedDir));

                  pendingFolderWarnings.add(deletedDir);

                  if (folderWarningScheduled == false)
                  {
                    folderWarningScheduled = true;
                    runOutsideFXThread(2500, () -> showDeletionWarnings(true));
                  }
                }
                else
                {
                  pendingFileWarnings.add(oldPathInfo.getFilePath());

                  if (fileWarningScheduled == false)
                  {
                    fileWarningScheduled = true;
                    runOutsideFXThread(2500, () -> showDeletionWarnings(false));
                  }
                }
              }
//              else if (watcherEvent.isDirectory())
//              {

                // Not-in-use folder deletions are handled by pruneAndRefresh on the FX thread.
                // Calling deleteFolderRecordTree here (on the watcher thread) would race with
                // the FX thread's pruneNode, with both problematically modifying the HyperCore
                // concurrently.

//              }
            }

            nullSwitch(generalEventHook, hook -> hook.accept(IndexEvent.delete(oldPathInfo.getFilePath(), watcherEvent.isDirectory())));

            // Evict the deleted path (and, for a folder, everything under it) from the registry's path
            // cache so stale entries don't linger. Records that point at it stay associated with it

            nullSwitch(evictionHook, hook -> hook.accept(oldPathInfo.getFilePath()));

            refreshNeeded = RefreshNeeded.PRUNE_AND_REFRESH;

            break;
          }

          case wekModify:
          {
            if (app.prefs.getBoolean(PrefKey.AUTO_IMPORT, true) && recentlyCreated.get().contains(newPath))
            {
              doImport(newPath);
            }

            nullSwitch(generalEventHook, hook -> hook.accept(IndexEvent.modify(newPath)));

            break;
          }

          case wekRename:
          {
            HyperPath hyperPath = oldPathInfo.getHyperPath();

            // For pictures and misc. files, whether the file is tracked is answered from the registry
            // under its old path

            boolean inUse = HyperPath.isInUseByRecords(hyperPath);

            // Evict the old path (and, for a folder, everything under it) from the registry's path cache;
            // the new path will be interned via FilePath.of() as needed. Records that point at the old
            // path stay associated with it until they are reassigned

            nullSwitch(evictionHook, hook -> hook.accept(oldPathInfo.getFilePath()));

            boolean untrackedFile = ((newPathInfo.getFileKind() == FileKind.fkFile) || (newPathInfo.getFileKind() == FileKind.fkUnknown)) && (inUse == false);

            if (untrackedFile)
            {
              if (app.prefs.getBoolean(PrefKey.AUTO_IMPORT, true) &&
                  (newPathInfo.getParentFolder() == db.getUnenteredFolder()) &&
                  ("pdf".equalsIgnoreCase(oldPathInfo.getFilePath().getExtensionOnly()) == false) &&
                  "pdf".equalsIgnoreCase(newPath.getExtensionOnly()))
              {
                doImport(newPath);
              }
            }
            else if (inUse)
            {
              if (watcherEvent.isDirectory())
                warningPopup("A folder that is in use by the database, \"" + oldPathInfo.getFilePath().toDbRelativeStr() +
                             "\", has been renamed from outside the program. This may or may not cause a data integrity problem. " +
                             "Changes to database folders should be made using the " + appTitle + " File Manager instead.");
              else
              {
                runOutsideFXThread(2000, () ->
                {
                  if ((newPath.exists() == false) || oldPathInfo.getFilePath().equals(newPath)) return;

                  runInFXThread(() ->
                  {
                    if (confirmDialog("A file that is in use by the database, \"" + oldPathInfo.getFilePath().toDbRelativeStr() +
                                      "\", has been renamed from outside the program." + System.lineSeparator() +
                                      "This may or may not cause a data integrity problem." + System.lineSeparator() +
                                      "Should the record be reassigned to \"" + newPath.toDbRelativeStr() + "\"?", true) == false)
                      return;

                    if (newPath.exists() == false)
                    {
                      warningPopup("The file \"" + newPath.toDbRelativeStr() + "\" no longer exists. Record was not changed.");
                      return;
                    }

                    hyperPath.assign(hyperPath.parentFolder(), newPath.getNameOnly());

                    HDT_RecordWithPath record = hyperPath.getRecord();

                    if (record == null)
                      return;

                    if ((record.getType() == hdtWorkFile) && (ui.activeTabEnum() == workTabEnum))
                    {
                      HDT_WorkFile workFile = (HDT_WorkFile) record;

                      if ((ui.activeRecord() instanceof HDT_Work activeWork) && workFile.works.contains(activeWork))
                      {
                        if      (ui.workHyperTab().wdc != null) ui.workHyperTab().wdc.btnCancel.fire();
                        else if (ui.workHyperTab().fdc != null) ui.workHyperTab().fdc.btnCancel.fire();

                        ui.workHyperTab().refreshFiles();
                      }
                    }
                    else if ((record.getType() == hdtMiscFile) && (ui.activeTabEnum() == fileTabEnum))
                    {
                      if (ui.fileHyperTab().fdc != null)
                        ui.fileHyperTab().fdc.btnCancel.fire();

                      ui.fileHyperTab().refreshFile();
                    }
                  });
                });
              }
            }

            if ((hyperPath != null) && watcherEvent.isDirectory())
            {
              // Reassigning the record's path mutates folder relations, so it is
              // FX-thread work like every other record mutation. It is queued
              // before registerTree queues its FX creation batch, so the batch's
              // create-if-missing lookup finds the record under its new path
              // rather than creating a duplicate.

              runInFXThread(() -> hyperPath.assign(hyperPath.parentFolder(), newPath.getNameOnly()));

              registerTree(newPath, failures);
            }

            nullSwitch(generalEventHook, hook -> hook.accept(IndexEvent.move(oldPathInfo.getFilePath(), newPath, watcherEvent.isDirectory())));

            if (refreshNeeded.ordinal() < RefreshNeeded.REFRESH.ordinal())
              refreshNeeded = RefreshNeeded.REFRESH;

            break;
          }

          default:
            break;
        }

        // Skip printing directory modify events; they're typically noise from Dropbox, antivirus, etc.

        if (consoleLogging && ((watcherEvent.kind != wekModify) || (watcherEvent.isDirectory() == false)))
        {
          if (bannerPrinted == false)
          {
            System.out.println("-----------------------------------");
            System.out.println("Folder watcher: new batch of events");
            System.out.println("-----------------------------------");
            bannerPrinted = true;
          }

          System.out.println(switch (watcherEvent.kind)
          {
            case wekCreate -> "Created: \""       + watcherEvent.newPathInfo + '"';
            case wekDelete -> "Deleted: \""       + watcherEvent.oldPathInfo + '"';
            case wekModify -> "Modified: \""      + watcherEvent.newPathInfo + '"';
            case wekRename -> "Renamed: \""       + watcherEvent.oldPathInfo +
                              "\" to: \""         + watcherEvent.newPathInfo.getFilePath().getNameOnly() + '"';
          });
        }
      }

      // Prune through the throttle rather than stopping the watcher first: called from this
      // thread, stop() would wait forever for this thread to end, and a restarted watcher would
      // lose its state about an inter-computer request and response.

      switch (refreshNeeded)
      {
        case PRUNE_AND_REFRESH : FileManager.pruneAndRefresh(false); break;
        case REFRESH           : FileManager.refresh(); break;
        default                : break;
      }

      if (failures.isEmpty()) return;

      IOException first = failures.getFirst();
      failures.stream().skip(1).forEach(first::addSuppressed);
      throw first;
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    /**
     * Registers a folder's tree as {@link #registerTree(FilePath)} does, adding a failure to the
     * given list instead of throwing it, so that the caller can go on with its other events.
     */
    private void registerTree(FilePath rootFilePath, List<IOException> failures)
    {
      try
      {
        registerTree(rootFilePath);
      }
      catch (IOException e)
      {
        failures.add(e);
      }
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    /**
     * Walks the directory subtree rooted at {@code rootFilePath} and ensures every
     * directory has a corresponding {@link org.hypernomicon.model.records.HDT_Folder HDT_Folder}
     * record and a registered {@link WatchKey}. This is how folders found on disk get
     * into the in-memory database model: every folder under the database root must
     * have a record (a fundamental invariant), and every folder must be watched so
     * that external changes (renames, deletions, new files) are detected and surfaced
     * to the user via the File Manager.
     * <p>
     * Called at watcher startup to establish the initial watch tree; on
     * {@code wekCreate} when a new directory appears and on {@code wekRename} to
     * re-register a renamed directory's subtree (both through
     * {@link #registerTree(FilePath, List)}, so that a failure does not stop the rest
     * of the batch); by the event loop when a directory is created in a folder that
     * does not have its record yet; and during
     * {@link WatcherThread#reconcileAfterOverflow reconcileAfterOverflow} to recover
     * after an {@code OVERFLOW} event, which means events were lost. The method is
     * idempotent: directories that already have records and watch keys are left
     * unchanged.
     * <p>
     * The walk itself only registers watch keys; directories found without records
     * get them in one FX-thread batch queued after the walk, even when the walk fails
     * partway (see {@link #walkAndRegister walkAndRegister} for why creation cannot
     * happen on this thread). Until that batch runs, such a directory's watch key maps
     * to no record and the event loop re-resolves it lazily.
     *
     * @param rootFilePath the root of the subtree to register
     * @throws IOException if the tree walk encounters an unrecoverable I/O error
     */
    private void registerTree(FilePath rootFilePath) throws IOException
    {
      List<FilePath> dirsMissingRecords = new ArrayList<>();

      // If the walk fails partway, the folders it reached are watched already, so they still get
      // their records

      try
      {
        walkAndRegister(rootFilePath, dirsMissingRecords);
      }
      finally
      {
        if (dirsMissingRecords.isEmpty() == false) runInFXThread(() ->
        {
          // The walk collected these in pre-order, so parents come before children
          // (and creation fills in any still-missing parents itself)

          dirsMissingRecords.stream().filter(FilePath::exists).forEach(dir -> HyperPath.folderRecordFor(dir, true));
        });
      }
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    private void walkAndRegister(FilePath rootFilePath, List<FilePath> dirsMissingRecords) throws IOException
    {
      Files.walkFileTree(rootFilePath.toPath(), new FileVisitor<>()
      {
        /**
         * Invoked for a directory before entries in the directory are visited.
         */
        @Override public FileVisitResult preVisitDirectory(Path path, BasicFileAttributes attrs) throws IOException
        {
          Objects.requireNonNull(path);
          Objects.requireNonNull(attrs);

          FilePath filePath = FilePath.of(path);

          if (filePath.exists() == false) return FileVisitResult.SKIP_SUBTREE;

          // The record lookup here is read-only on purpose. Creating a missing
          // folder record on this thread would mutate the parent-folder relation
          // while the FX thread may be iterating a live childFolders list (the
          // File Manager's records column walks folder subtrees during layout),
          // which throws ConcurrentModificationException. Missing records are
          // created in one FX-thread batch after the walk instead, the same
          // discipline the deletion path follows. A null map value is fine: the
          // event loop re-resolves it lazily, normally after the batch has run
          // (the event loop says what happens to an event that comes first).

          HDT_Folder folder = HyperPath.existingFolderRecordAtExactly(filePath);

          if (folder == null)
            dirsMissingRecords.add(filePath);

          watchKeyToDir.put(path.register(watcher, ENTRY_CREATE, ENTRY_DELETE, ENTRY_MODIFY), folder);

          return FileVisitResult.CONTINUE;
        }

        /**
         * Invoked for a file in a directory.
         */
        @Override public FileVisitResult visitFile(Path path, BasicFileAttributes attrs)
        {
          Objects.requireNonNull(path);
          Objects.requireNonNull(attrs);
          return FileVisitResult.CONTINUE;
        }

        /**
         * Invoked for a file that could not be visited.
         */
        @Override public FileVisitResult visitFileFailed(Path path, IOException exc) throws IOException
        {
          Objects.requireNonNull(path);

          if (FilePath.of(path).exists() == false) return FileVisitResult.CONTINUE; // If folder doesn't exist just keep going

          throw exc;
        }

        /**
         * Invoked for a directory after entries in the directory, and all of their
         * descendants, have been visited.
         */
        @Override public FileVisitResult postVisitDirectory(Path path, IOException exc) throws IOException
        {
          Objects.requireNonNull(path);

          if (exc != null) throw exc;

          return FileVisitResult.CONTINUE;
        }
      });
    }

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    private boolean handleInterComputerMessage()
    {
      if (sentResponse)
      {
        if (db.getRequestMessageFilePath(false).exists())
          return false;

        sentResponse = false;

        FileDeletion.ofFile(db.getResponseMessageFilePath(false)).nonInteractiveLogErrors().execute();

        if (requestType == hmtUnlockRequest)
        {
          done = true;

          Platform.runLater(() -> ui.shutDown(ShutDownMode.FromOtherComputer));
        }

        return true;
      }

      InterComputerMsg receivedMsg = InterComputerMsg.checkForMessage(db.getRequestMessageFilePath(false));

      if (receivedMsg == null)
        return false;

      requestType = hmtNone;
      String compName = getComputerName();

      if (receivedMsg.getDest().equals(compName))
        requestType = receivedMsg.getType();

      try
      {
        switch (requestType)
        {
          case hmtEchoRequest :

            new InterComputerMsg(compName, receivedMsg.getSource(), hmtEchoReply).writeToFile(false);
            sentResponse = true;
            return true;

          case hmtUnlockRequest :

            new InterComputerMsg(compName, receivedMsg.getSource(), hmtUnlockComplete).writeToFile(false);
            sentResponse = true;
            return true;

          default :
            return true;
        }
      }
      catch (IOException e)
      {
        logThrowable(e);
        return true;
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private volatile WatchService watcher;
  private volatile WatcherThread watcherThread;

  private final Supplier<FilePathSet> recentlyCreated = Suppliers.memoize(FilePathSet::new);
  private final Map<WatchKey, HDT_Folder> watchKeyToDir = new HashMap<>();
  public static final long FOLDER_TREE_WATCHER_POLL_TIME_MS = 250L;
  private volatile boolean stopRequested = false,
                           stopped = true,
                           disabled = false;

  public void disable()              { stop(); disabled = true; }
  public void enable()               { disabled = false; }
  public boolean isDisabled()        { return disabled; }
  public boolean isRunning()         { return (stopped == false) && HyperThread.isRunning(watcherThread); }
  public boolean isOnWatcherThread() { return Thread.currentThread() == watcherThread; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("resource")  // WatchService stored in field, closed by stop()
  public synchronized boolean createNewWatcherAndStart()
  {
    stop();

    if (disabled || db.isOffline()) return false;

    try
    {
      watcher = FileSystems.getDefault().newWatchService();
    }
    catch (IOException e)
    {
      logThrowable(e);
      return falseWithErrorPopup("Unable to start watch service: " + getThrowableMessage(e));
    }

    start();

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void start()
  {
    if (watcherThread != null)
    {
      if (watcherThread.isAlive()) return;
      stop();
    }

    (watcherThread = new WatcherThread()).start();
    stopped = false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public synchronized boolean stop()
  {
    boolean wasRunning = isRunning();

    if (HyperThread.isRunning(watcherThread))
    {
      stopRequested = true;
      try { watcherThread.join(); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
    }

    if ((watcher != null) && (stopped == false))
    {
      try
      {
        watcher.close();
        stopped = true;

        if (consoleLogging)
          System.out.println("Watcher closed");
      }
      catch (IOException e)
      {
        logThrowable(e);
      }
    }

    watcherThread = null;
    watchKeyToDir.clear();
    return wasRunning;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

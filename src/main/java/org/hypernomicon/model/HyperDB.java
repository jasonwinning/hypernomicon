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

package org.hypernomicon.model;

import static java.util.Collections.*;

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.PopupDialog.DialogResult.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.util.UIUtil.*;

import javafx.concurrent.Worker.State;
import javafx.scene.control.Alert.AlertType;

import java.io.InputStream;
import java.io.IOException;
import java.nio.file.*;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.*;
import java.util.Map.Entry;
import java.util.stream.Collectors;

import org.apache.commons.io.FileUtils;

import org.hypernomicon.*;
import org.hypernomicon.fts.DatabaseSketch;
import org.hypernomicon.fts.FullTextIndexer;
import org.hypernomicon.model.Exceptions.*;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.util.PopupDialog;
import org.hypernomicon.util.PopupDialog.DialogResult;
import org.hypernomicon.util.VersionNumber;
import org.hypernomicon.util.file.*;
import org.hypernomicon.util.file.deletion.FileDeletion;
import org.hypernomicon.view.mainText.MainTextCtrlr;

import com.google.common.collect.SetMultimap;

//---------------------------------------------------------------------------

public final class HyperDB extends AbstractHyperDB
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static final Object DB_LOCK = new Object();

  public static AbstractHyperDB db;

  private final FolderTreeWatcher folderTreeWatcher;
  private final FullTextIndexer fullTextIndexer = new FullTextIndexer();

  private FilePath lockFilePath = null;

//---------------------------------------------------------------------------

  private HyperDB(FolderTreeWatcher folderTreeWatcher)
  {
    this.folderTreeWatcher = folderTreeWatcher;

    synchronized(DB_LOCK)
    {
      if (db != null)
        throw new UnsupportedOperationException("Only one database can be instantiated.");

      db = this;
    }
  }

//---------------------------------------------------------------------------

  public static void create(FolderTreeWatcher folderTreeWatcher)
  {
    noOp(new HyperDB(folderTreeWatcher));
  }

//---------------------------------------------------------------------------

  @Override protected void populateFilePathRegistry()          { registryAccessor.populate(rootFilePath); }
  @Override protected void garbageCollectDatabaseRegistry()    { DatabaseRegistry.garbageCollect(dbID); }
  @Override protected FolderTreeWatcher getFolderTreeWatcher() { return folderTreeWatcher; }
  @Override public FullTextIndexer getFullTextIndexer()        { return ftsEnabledOnThisComputer() ? fullTextIndexer : null; }

  @Override protected void updateRunningInstancesFile(FilePath newRootFilePath) { InterProcClient.updateRunningInstancesFile(newRootFilePath); }

  public static String getTypeName(RecordType type) { return nullSwitch(getTag(type), type == hdtNone ? "All" : "Unknown", tag -> tag.header); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean checkDatabaseIdentity()
  {
    if (strNullOrBlank(dbID))
    {
      // Legacy database or blank template: assign a new DBID (no collision check needed)

      dbID = randomAlphanumericStr(16);
      prefs.put(PrefKey.DB_ID, dbID);
      DatabaseRegistry.registerDatabase(dbID, rootFilePath);
      persistSketch(null);
      return true;
    }

    FilePath existingPath = DatabaseRegistry.findByDBID(dbID);

    if (existingPath == null)
    {
      // First time this database is seen in the registry

      DatabaseRegistry.registerDatabase(dbID, rootFilePath);
      persistSketch(null);
      return true;
    }

    if (existingPath.equals(rootFilePath))
    {
      // Same database at same path: normal case

      DatabaseRegistry.registerDatabase(dbID, rootFilePath);
      persistSketch(null);
      return true;
    }

    // DBID collision at a different path: moved or copied?

    String promptMessage;

    DatabaseSketch currentSketch = DatabaseSketch.compute(allRecords());
    FilePath indexDir = DatabaseRegistry.resolveIndexDir(dbID);
    DatabaseSketch existingSketch = (indexDir == null) ? null : DatabaseSketch.readFrom(indexDir.resolve(DatabaseSketch.FILE_NAME));

    if ((existingSketch != null) && currentSketch.isVerySimilarTo(existingSketch))
      promptMessage = "This database appears to have been moved or copied from:\n" + existingPath +
                      "\n\nWill both databases continue to exist, or only this one?";
    else
      promptMessage = "This database appears to be derived from an existing database at:\n" + existingPath +
                      "\n\nWill both databases continue to exist, or only this one?";

    DialogResult response = new PopupDialog(promptMessage)
      .addButton("Only this one", mrMove)
      .addButton("Both", mrCopy)
      .addButton("Cancel", mrCancel)
      .showModal();

    if (response == mrCancel)
      return false;

    if (response == mrMove)
    {
      // Moved: update the root path in the existing registry entry

      DatabaseRegistry.registerDatabase(dbID, rootFilePath);
    }
    else
    {
      // Copied: regenerate DBID for this database

      dbID = randomAlphanumericStr(16);
      prefs.put(PrefKey.DB_ID, dbID);
      DatabaseRegistry.registerDatabase(dbID, rootFilePath);
    }

    persistSketch(currentSketch);

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void persistSketch(DatabaseSketch sketch)
  {
    try
    {
      FilePath indexDir = DatabaseRegistry.resolveIndexDir(dbID);
      if (indexDir == null) return;

      if (sketch == null)
        sketch = DatabaseSketch.compute(allRecords());

      sketch.writeTo(indexDir.resolve(DatabaseSketch.FILE_NAME));
    }
    catch (Exception e)
    {
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean loadFromXMLFiles(List<FilePath> xmlFileList, boolean creatingNew, EnumMap<RecordType, VersionNumber> recordTypeToDataVersion, SetMultimap<Integer, Integer> workIDtoInvIDs)
  {
    return new HyperTask("LoadDatabase", "Loading database from folder " + rootFilePath + "...") { @Override protected void call() throws HyperDataException, CancelledTaskException
    {
      totalCount = 0;

      try
      {
        for (FilePath filePath : xmlFileList)
        {
          if (filePath.exists() == false)
            throw new HyperDataException("Unable to load database. Reason: File does not exist: " + filePath);

          totalCount += filePath.size();
        }
      }
      catch (IOException e) { throw new HyperDataException(e); }

      for (FilePath filePath : xmlFileList) loadFromXMLFile(creatingNew, filePath, recordTypeToDataVersion, workIDtoInvIDs, this);

    }}.setShowDialogImmediately(true).runWithProgressDialog() == State.SUCCEEDED;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void loadFromXMLFile(boolean creatingNew, FilePath filePath, EnumMap<RecordType, VersionNumber> recordTypeToDataVersion,
                               SetMultimap<Integer, Integer> workIDtoInvIDs, HyperTask task) throws HyperDataException, CancelledTaskException
  {
    String fileDescription = filePath.toString(),
           fileName        = filePath.getNameOnly().toString();

    try
    {
      long fileSize = filePath.size();

      try (InputStream is = Files.newInputStream(filePath.toPath()))
      {
        loadFromXMLStream(creatingNew, is, recordTypeToDataVersion, workIDtoInvIDs, fileDescription, fileName, fileSize, task);
      }
    }
    catch (IOException e)
    {
      throw new HyperDataException(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public FilePath getRequestMessageFilePath(boolean useAppPrefs)
  {
    return useAppPrefs ?
      FilePath.of(app.prefs.get(PrefKey.SOURCE_PATH, "")).resolve(REQUEST_MSG_FILE_NAME)
    :
      getRootPath(REQUEST_MSG_FILE_NAME);
  }

  @Override public FilePath getResponseMessageFilePath(boolean useAppPrefs)
  {
    return useAppPrefs ?
      FilePath.of(app.prefs.get(PrefKey.SOURCE_PATH, "")).resolve(RESPONSE_MSG_FILE_NAME)
    :
      getRootPath(RESPONSE_MSG_FILE_NAME);
  }

  @Override public FilePath getLockFilePath(boolean useAppPrefs)
  {
    return useAppPrefs ?
      FilePath.of(app.prefs.get(PrefKey.SOURCE_PATH, "")).resolve(LOCK_FILE_NAME)
    :
      getRootPath(LOCK_FILE_NAME);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public enum HDB_MessageType
  {
    hmtNone,
    hmtEchoRequest,
    hmtEchoReply,
    hmtUnlockRequest,
    hmtUnlockComplete
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String getLockOwner()
  {
    FilePath filePath = getLockFilePath(true);

    if (filePath.exists())
    {
      List<String> s;

      try { s = filePath.readToStrList(); }
      catch (IOException e) { return "[Unknown]"; }

      if (collEmpty(s) == false)
        return s.getFirst();
    }

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String getOtherLockOwner()
  {
    String owner = getLockOwner();

    if ((owner != null) && (getComputerName().equals(owner) == false))
      return owner;

    FileDeletion.ofFile(getLockFilePath           (true)).interactive().execute();
    FileDeletion.ofFile(getRequestMessageFilePath (true)).interactive().execute();
    FileDeletion.ofFile(getResponseMessageFilePath(true)).interactive().execute();

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void lock() throws IOException
  {
    lockFilePath = getLockFilePath(true);

    FileUtils.writeLines(lockFilePath.toFile(), singletonList(getComputerName()));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void unlock()
  {
    if (FilePath.isEmpty(lockFilePath)) return;

    FileDeletion.ofFile(lockFilePath).interactive().execute();
    lockFilePath = null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void updateFilenameRules() throws IOException
  {
    FilenameRules.updateForPath(rootFilePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void loadMainTextTemplates()
  {
    mainTextTemplates.clear();

    FilePath folderPath = xmlPath().resolve(DESC_TEMPLATE_FOLDER_NAME);

    if (folderPath.exists() == false) return;

    for (RecordType recordType : streamToIterable(MainTextCtrlr.displayedTypesStream()))
    {
      FilePath filePath = mainTextTemplateFilePath(recordType);
      if (filePath.exists() == false) continue;

      List<String> s;

      try { s = filePath.readToStrList(); }
      catch (IOException e)
      {
        errorPopup("An error occurred while trying to read description template files: " + getThrowableMessage(e));
        return;
      }

      mainTextTemplates.put(recordType, strListToStr(s, true));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void updateMainTextTemplate(RecordType recordType, String html) throws IOException
  {
    FilePath folderPath = xmlPath().resolve(DESC_TEMPLATE_FOLDER_NAME);

    if (folderPath.exists() == false)
      folderPath.createDirectory();

    FileUtils.writeLines(mainTextTemplateFilePath(recordType).toFile(), convertMultiLineStrToStrList(html, false));
    mainTextTemplates.put(recordType, html);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String getMainTextTemplate(RecordType recordType)
  {
    return mainTextTemplates.get(recordType);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private FilePath mainTextTemplateFilePath(RecordType recordType)
  {
    String fileName = recordType == hdtDebate ? "Debate" : FilePath.removeInvalidFileNameChars(getTag(recordType).header);

    return xmlPath().resolve(DESC_TEMPLATE_FOLDER_NAME, fileName + ".html");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void fileNoLongerInUse(FilePath filePath)
  {
    if (recordDeletionTestInProgress) return;

    if (isDeletionInProgress() == false)
    {
      if (confirmDialog("No more records will be assigned to the file: \"" + filePath + "\". Should the file be permanently deleted?", false))
      {
        FileDeletion.ofFile(filePath).interactive().execute();
      }

      return;
    }

    if (deleteFileAnswer == mrNone)
    {
      switch (seriesConfirmDialog("No more records will be assigned to the file: \"" + filePath + "\". Should the file be permanently deleted?"))
      {
        case mrYes      : break;
        case mrNoToAll  : deleteFileAnswer = mrNoToAll;  break;
        case mrYesToAll : deleteFileAnswer = mrYesToAll; break;
        default         : return;
      }
    }

    if (deleteFileAnswer == mrNoToAll) return;

    if (folderTreeWatcher.isDisabled() == false)
    {
      folderTreeWatcher.stop();
      folderTreeWatcher.disable();
    }

    FileDeletion.ofFile(filePath).interactive().execute();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void readSettings() throws HyperDataException
  {
    try (InputStream is = Files.newInputStream(xmlPath(SETTINGS_FILE_NAME).toPath()))
    {
      readSettingsFromStream(is);
    }
    catch (IOException e)
    {
      throw new HyperDataException("An error occurred while attempting to read database settings: " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean bringAllRecordsOnline()
  {
    return new HyperTask("BringDatabaseOnline", "Starting database session...", totalRecordCount()) { @Override protected void call() throws HyperDataException, CancelledTaskException
    {
      bringAllDatasetsOnline(this);

    }}.setShowDialogImmediately(true).runWithProgressDialog() == State.SUCCEEDED;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void saveSourcePathToSystemSettings(String newPathStr)
  {
    app.prefs.put(PrefKey.SOURCE_PATH, newPathStr);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public FilePath extPath()
  {
    String path = app.prefs.get(PrefKey.EXT_FILES_1, "");
    return path.isBlank() ? null : FilePath.of(path);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean checkChecksums()
  {
    for (Entry<String, String> entry : xmlChecksums.entrySet())
    {
      String hex;

      try (InputStream is = Files.newInputStream(xmlPath(entry.getKey()).toPath()))
      {
        hex = md5Hex(is);
      }
      catch (NoSuchFileException e)
      {
        hex = "";  // A file deleted from outside was changed from outside
      }
      catch (IOException e)
      {
        // The file may or may not have been changed; it could not be read, for example because
        // another process had it open, so say that instead of reporting a change

        if (confirmDialog("Unable to check whether " + entry.getKey() + " was changed\nfrom outside of this instance of " + appTitle +
                          ", because it could not be read:\n\n" + getThrowableMessage(e) + "\n\nSave anyway?", false))
          continue;

        return false;
      }

      if (hex.equalsIgnoreCase(entry.getValue()) == false)
      {
        if (confirmDialog("Changes have been made to the XML files from outside of this instance of " + appTitle + ". Overwrite these changes?", false))
          break;

        return false;
      }
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override MentionsIndex createMentionsIndex(List<Runnable> completeHandlers)
  {
    return new MentionsIndex(completeHandlers, true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void checkWhetherFoldersExist()
  {
    cleanupLeftoverLockProbeDirectories();

    List<FilePath> missingFolders = new ArrayList<>();
    getRootFolder().checkExists(missingFolders);

    if (missingFolders.isEmpty())
      return;

    String headerText = "Each folder shown below is referred to by one or more database records but cannot be found." + System.lineSeparator() +
                        "Next time, only use the " + appTitle + " File Manager to move, rename, or delete database folders.";

    String folderList = missingFolders.stream().map(folder -> folder + System.lineSeparator()).collect(Collectors.joining());

    String title = missingFolders.size() == 1 ? "Missing Folder" : missingFolders.size() + " Missing Folders";

    longMessagePopup(title, AlertType.WARNING, headerText, folderList);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Scan the database folder tree for directories left behind by a crashed
   * {@link FilePath#canObtainLock()} probe-rename and rename them back to
   * their original names. Best-effort; failures are logged and skipped.
   */
  private void cleanupLeftoverLockProbeDirectories()
  {
    try
    {
      Files.walkFileTree(getRootPath().toPath(), new SimpleFileVisitor<>()
      {
        @Override public FileVisitResult preVisitDirectory(Path dir, BasicFileAttributes attrs)
        {
          String dirName = dir.getFileName().toString();
          int probeNdx = dirName.indexOf(LOCK_PROBE_SUFFIX);

          if (probeNdx > 0)
          {
            String originalName = dirName.substring(0, probeNdx);
            Path originalPath = dir.resolveSibling(originalName);

            if (Files.exists(originalPath) == false)
            {
              try
              {
                Files.move(dir, originalPath);
              }
              catch (IOException e)
              {
                logThrowable(e);
              }
            }

            return FileVisitResult.SKIP_SUBTREE;
          }

          return FileVisitResult.CONTINUE;
        }

        @Override public FileVisitResult visitFileFailed(Path file, IOException e)
        {
          return FileVisitResult.SKIP_SUBTREE;
        }
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

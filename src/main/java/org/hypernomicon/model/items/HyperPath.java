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

package org.hypernomicon.model.items;

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.*;

import org.hypernomicon.model.AbstractHyperDB;
import org.hypernomicon.model.Exceptions.*;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.relations.HyperObjPointer;
import org.hypernomicon.util.file.*;

//---------------------------------------------------------------------------

/**
 * Associates a database record with a location in the filesystem, expressed as a parent
 * {@link HDT_Folder} and a leaf filename.
 * <p>
 * Every {@link HDT_RecordWithPath} owns a HyperPath. The concrete record types that use it are:
 * <ul>
 *   <li>{@link HDT_Folder}: the folder itself; the parent folder pointer is the
 *       {@code rtParentFolderOfFolder} relation, and the filename is the directory name.</li>
 *   <li>{@link HDT_WorkFile}: a file attached to one or more works (via
 *       {@code rtFolderOfWorkFile}).</li>
 *   <li>{@link HDT_MiscFile}: a miscellaneous file record (via
 *       {@code rtFolderOfMiscFile}).</li>
 *   <li>{@link HDT_Person}: a person's picture file (via
 *       {@code rtPictureFolderOfPerson}).</li>
 * </ul>
 * {@link HDT_Note} and {@link HDT_Work} also implement {@code HDT_RecordWithPath} but delegate
 * to the path of a related folder or work-file record rather than owning a HyperPath directly.
 *
 * <h2>Path Resolution</h2>
 * The full filesystem path is never stored; instead, {@link #filePath()} dynamically resolves it
 * by walking the parent-folder chain: {@code parentFolder().filePath().resolve(fileName)}. This
 * means re-parenting a single folder record automatically fixes the resolved paths of all
 * descendants without updating any other records.
 *
 * <h2>Path Registry</h2>
 * Every non-empty HyperPath registers itself in the {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry}, which maps full
 * filesystem paths to sets of HyperPath instances. This enables efficient O(1) reverse lookup
 * from a filesystem path to the record(s) that reference it (see {@link #getHyperPathSetForFilePath}).
 *
 * <h2>"In Use" Semantics</h2>
 * A file or folder is considered "in use" when its HyperPath has associated database records
 * (see {@link #isInUse()} and {@link #isInUseByRecords()}). This distinction drives file-management
 * decisions throughout the application: whether the FileManager requires deletion confirmation,
 * whether the FolderTreeWatcher warns about external renames, and whether missing folders are
 * reported.
 *
 * @see HDT_RecordWithPath
 * @see #filePath()
 * @see #getHyperPathSetForFilePath(FilePath)
 */
public class HyperPath
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static final HyperPath EmptyPath = new HyperPath(null);

  private static volatile RegistryAccessor registryAccessor;

  private final HyperObjPointer<? extends HDT_RecordWithPath, HDT_Folder> folderPtr;
  private final HDT_RecordWithPath record;
  private HDT_Folder folder = null;
  private FilePath fileName = null;

//---------------------------------------------------------------------------

  /**
   * Set (or clear) the {@link RegistryAccessor} used by all HyperPath instances.
   * Called by {@link AbstractHyperDB} during database session start and close.
   * When setting a non-null accessor, all existing HyperPath instances are automatically
   * registered with the registry.
   *
   * @param accessor the accessor to set, or {@code null} to clear it on database close
   */
  public static void setRegistryAccessor(RegistryAccessor accessor)
  {
    if ((accessor != null) && (isStartingDBSession() == false) && (isUnitTestThread() == false))
      throw new IllegalStateException("RegistryAccessor can only be set during DB initialization or in a unit test.");

    registryAccessor = accessor;

    if (accessor != null)
      registerAllHyperPaths();
  }

//---------------------------------------------------------------------------

  public HyperPath(HyperObjPointer<? extends HDT_RecordWithPath, HDT_Folder> folderPtr, HDT_RecordWithPath record)
  {
    this.folderPtr = folderPtr;
    this.record = record;
  }

//---------------------------------------------------------------------------

  public HyperPath(FilePath filePath)
  {
    folderPtr = null;
    record = null;

    if (FilePath.isEmpty(filePath))
      return;

    if (filePath.isUnderDbRoot() == false)
    {
      internalErrorPopup(90177);
      return;
    }

    if (getHyperPathSetForFilePath(filePath).isEmpty() == false)
    {
      internalErrorPopup(90178);
      return;
    }

    // The folder that holds the entry. Looking up the entry's own path instead would find nothing for a
    // directory without a record, and the path would then have no folder: filePath() would return the bare name

    folder = folderRecordFor(filePath.getParent(), false);
    assignNameInternal(filePath.getNameOnly());
  }

//---------------------------------------------------------------------------

  public HDT_RecordWithPath getRecord()     { return record; }
  public RecordType         getRecordType() { return HDT_Record.getTypeSafe(record); }
  public FilePath           getFileName()   { return fileName; }
  public HDT_Folder         parentFolder()  { return folderPtr == null ? folder : folderPtr.get(); }

  /** @see #isEmpty() */
  public boolean isNotEmpty()               { return isEmpty() == false; }

  @Override public String toString()        { return filePath().toString(); }

  public static final Collection<Tag> FOLDER_TAGS = EnumSet.of(tagFolder, tagParentFolder, tagPictureFolder);

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Return whether this path has no filename assigned. A HyperPath is empty when it has not
   * been associated with a file or folder on disk.
   * <p>
   * The root folder is a special case: it always returns {@code false} even though its
   * {@code fileName} field is empty, because the root folder's path is resolved via
   * {@link org.hypernomicon.model.AbstractHyperDB#getRootPath() db.getRootPath()} rather than
   * from a stored filename.
   *
   * @return True if this path has no filename and is not the root folder
   */
  public boolean isEmpty()
  {
    return (record != null) && (record.getType() == hdtFolder) && (record.getID() == ROOT_FOLDER_ID) ?
      false
    :
      FilePath.isEmpty(fileName);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static final String ROOT_PATH_STR = "<Root>";

  /**
   * Return the display name for this path. For the root folder this is the constant
   * {@code "<Root>"}; for all other paths it is the leaf filename, or an empty string
   * if no filename has been assigned.
   *
   * @return The display name
   */
  public String getNameStr()
  {
    return (record != null) && (record.getType() == hdtFolder) && (record.getID() == ROOT_FOLDER_ID) ?
      ROOT_PATH_STR
    :
      (fileName == null ? "" : fileName.getNameOnly().toString());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** @see #clear(boolean) */
  public void clear() { clear(true); }

  /**
   * Dissociate this path from its parent folder and filename, resetting the folder pointer to
   * {@code -1} and removing the association from the {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry}.
   * <p>
   * If {@code deleteFile} is true and no other {@link HyperPath} still references the same
   * physical file, the database is notified that the file is no longer in use (which may
   * trigger deletion of the physical file). Pass {@code false} when the file on disk has
   * already been deleted or will be handled separately by the caller.
   *
   * @param deleteFile Whether to notify the database that the file may no longer be in use
   */
  public void clear(boolean deleteFile)
  {
    FilePath filePath = filePath();

    assignNameInternal(null);  // Must precede folder pointer clear; assignNameInternal needs filePath() to resolve the full path for registry removal

    if (folderPtr != null)
      folderPtr.setID(-1);
    else
      folder = null;

    if (deleteFile)
      notifyIfNoLongerInUse(filePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void notifyIfNoLongerInUse(FilePath filePath)
  {
    if (FilePath.isEmpty(filePath)   ||
        (filePath.exists() == false) ||
        (filePath.isFile() == false))   return;

    if (getHyperPathSetForFilePath(filePath).isEmpty())
      db.fileNoLongerInUse(filePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Return the set of {@link HyperPath} instances whose resolved file path equals the given path.
   * <p>
   * Delegates to the {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry} for a direct O(1) full-path lookup.
   *
   * @param filePath The filesystem path to look up
   * @return A set of matching {@code HyperPath} instances, or an empty set if none match
   */
  public static Set<HyperPath> getHyperPathSetForFilePath(FilePath filePath)
  {
    return registryAccessor != null ? registryAccessor.getHyperPaths(filePath) : new HashSet<>();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Resolves the most specific record associated with the given file path
   * and page number. For work files referenced by multiple works (e.g., a
   * multi-volume PDF), selects the work whose page range for this file is
   * the smallest that still contains the given page (most specific wins).
   *
   * @param filePath   The absolute file path to resolve
   * @param pageNumber The 1-based page number of interest, or {@code <= 0} if not applicable
   * @return The most specific record, or {@code null} if the file has no record association
   */
  public static HDT_RecordWithFilePath resolveRecordForPage(FilePath filePath, int pageNumber)
  {
    Set<HyperPath> hyperPaths = getHyperPathSetForFilePath(filePath);

    if (collEmpty(hyperPaths))
      return null;

    HDT_Work bestWork = HDT_WorkFile.smallestCoveringWork(hyperPaths, pageNumber, pageNumber);
    if (bestWork != null) return bestWork;

    // No associated work covers the page; fall back to the record that owns the file

    return existingFileRecordAt(filePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public FilePath filePath()
  {
    if ((record != null) && (record.getType() == hdtFolder) && (record.getID() == ROOT_FOLDER_ID))
      return db.getRootPath();

    if (FilePath.isEmpty(fileName)) return null;

    return nullSwitch(parentFolder()    , fileName, pFolder  ->
           nullSwitch(pFolder.filePath(), fileName, parentFP -> parentFP.resolve(fileName)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Look up (and optionally create) the {@link HDT_Folder} record for a filesystem path.
   * <p>
   * The path must be inside the database root folder; if it is not, {@code null} is returned.
   * If a folder record already exists for the path (found via the {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry}), it is
   * returned immediately. Otherwise, if the directory exists on disk and {@code doCreateRecord}
   * is {@code true}, the method recursively ensures that all ancestor folders up to the database
   * root have records, then creates a new {@code HDT_Folder} record for this path. The new
   * record's creation/modified/view dates are taken from the directory's filesystem attributes.
   * <p>
   * When {@code doCreateRecord} is {@code false}, the method only returns a record that already
   * exists in the registry, for the path as given or for the directory it normalizes to. No
   * records are created and no side effects occur. To look up the record registered for exactly
   * a path, with no normalization, use {@link #existingFolderRecordAtExactly(FilePath)}.
   * <p>
   * This method is {@code synchronized} because it is called from more than one thread: the FX
   * thread (UI operations, and the batch in which the FolderTreeWatcher's {@code registerTree}
   * has the FX thread create the records its walk found missing) and the thread of the File
   * Manager's paste task, which creates the folder records of its destination directories.
   * The check-then-create sequence (lookup in the registry, then
   * {@code createNewRecordFromState}) must be atomic to prevent duplicate records or stale
   * state when two threads attempt to create a folder record for the same path.
   *
   * @param filePath       The filesystem path of the directory. A path that has a folder record is
   *                       taken as a directory's whether or not the directory still exists on disk.
   *                       Otherwise, if it points to a file rather than a directory, it is normalized
   *                       to the containing directory first; a vanished directory that has no folder
   *                       record can't be told from a file's path and so resolves to its parent folder.
   * @param doCreateRecord If {@code true}, create new folder records as needed for this path and
   *                       any ancestor paths that lack records. If {@code false}, only return an
   *                       existing record or {@code null}.
   * @return The {@code HDT_Folder} record for the given path, or {@code null} if the path is
   *         outside the database root, does not exist on disk, or {@code doCreateRecord} is
   *         {@code false} and no record exists.
   */
  public static synchronized HDT_Folder folderRecordFor(FilePath filePath, boolean doCreateRecord)
  {
    // Look the path up as given before normalizing it: getDirOnly() can't tell a vanished directory
    // from a file and would resolve it to the parent folder, but a folder record settles the question

    HDT_Folder folder = existingFolderRecordAtExactly(filePath);
    if (folder != null) return folder;

    filePath = filePath.getDirOnly();

    if (db.getRootPath().contains(filePath) == false)  // the path is not in the database folder tree
      return null;

    folder = existingFolderRecordAtExactly(filePath);
    if (folder != null) return folder;

    if ((doCreateRecord == false) || (filePath.exists() == false)) return null;

    HDT_Folder parentRecord = folderRecordFor(filePath.getParent(), true);

    if (parentRecord == null) return null;

    RecordState recordState = new RecordState(hdtFolder);

    try
    {
      BasicFileAttributes attribs = Files.readAttributes(filePath.toPath(), BasicFileAttributes.class);

      recordState.creationDate = attribs.creationTime    ().toInstant();
      recordState.modifiedDate = attribs.lastModifiedTime().toInstant();
      recordState.viewDate     = attribs.lastAccessTime  ().toInstant();
    }
    catch (IOException e) { noOp(); }

    HDT_Folder newFolder;

    try
    {
      newFolder = db.createNewRecordFromState(recordState, true);
    }
    catch (DuplicateRecordException | RelationCycleException | SearchKeyException | RestoreException e)
    {
      throw newAssertionError(e);
    }
    catch (HDB_InternalError e)
    {
      errorPopup(e);
      return null;
    }

    newFolder.getPath().assignInternal(parentRecord, filePath.getNameOnly());

    return newFolder;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns the folder record registered for exactly the given path, whether or not the directory
   * still exists on disk. Unlike {@link #folderRecordFor(FilePath, boolean)}, this never
   * normalizes a file's path to its containing directory and never creates a record.
   *
   * @param filePath The filesystem path of the directory
   * @return The {@code HDT_Folder} record registered for exactly {@code filePath}, or {@code null}
   *         if there is none
   */
  public static HDT_Folder existingFolderRecordAtExactly(FilePath filePath)
  {
    return (HDT_Folder) findFirst(getHyperPathSetForFilePath(filePath), hyperPath -> hyperPath.getRecordType() == hdtFolder, HyperPath::getRecord);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static HDT_RecordWithPath createRecordAssignedToPath(RecordType type, FilePath filePath)
  {
    if ((type != hdtWorkFile) && (type != hdtMiscFile))
    {
      internalErrorPopup(42221);
      return null;
    }

    if (filePath.isDirectory())
    {
      internalErrorPopup(42231);
      return null;
    }

    HDT_Folder folder = folderRecordFor(filePath.getDirOnly(), true);
    if (folder == null) return null;

    HDT_RecordWithPath file = db.createNewBlankRecord(type);
    file.getPath().assign(folder, filePath.getNameOnly());

    return file;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns the file record registered for the given path: a work file, misc. file or person (whose
   * path is the picture), or {@code null} if there is none. The path is looked up as given, and only
   * records whose path is a file are considered, so a directory's path yields null even when it has
   * a folder record. The record at a work file's path is the work file, never a work; for the work
   * covering a page of the file, see {@link #resolveRecordForPage(FilePath, int)}.
   *
   * @param filePath The path to look up
   * @return The file record registered for that path, or {@code null}
   */
  public static HDT_RecordWithFilePath existingFileRecordAt(FilePath filePath)
  {
    return findFirstHaving(getHyperPathSetForFilePath(filePath), hyperPath ->
      (hyperPath.getRecord() instanceof HDT_RecordWithFilePath fileRecord) ? fileRecord : null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String alreadyInUseMessage(FilePath filePath, HDT_RecordWithPath existingRecord)
  {
    return switch (existingRecord.getType())
    {
      case hdtWorkFile ->
      {
        HDT_WorkFile workFile = (HDT_WorkFile) existingRecord;
        yield workFile.works.isEmpty() ?
          "The file: " + filePath + " is already in use as a work file, ID: " + workFile.getID()
        :
          "The file: " + filePath + " is already in use as a work file, work record ID: " + workFile.works.getFirst().getID();
      }

      case hdtMiscFile -> "The file: " + filePath + " is already in use as a miscellaneous file, record ID: " + existingRecord.getID();
      case hdtPerson   -> "The file: " + filePath + " is already in use as a picture, person record ID: " + existingRecord.getID();
      default          -> "The file: " + filePath + " is already in use. Record type: " + getTypeName(existingRecord.getType()) + " ID: " + existingRecord.getID();
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Move this file to a different folder, optionally renaming it. The physical move is
   * performed by {@link FilePath#moveTo}, which delegates to {@link FilePath#filesMove}
   * for watcher stop/restart, registry eviction, and FTS index notification. After the
   * physical move, updates all HyperPath instances that referenced the old path to point
   * to the new location via {@link #assign}.
   * <p>
   * Only valid for files; throws {@code HDB_InternalError} if this path is a directory
   * (directory moves use {@link HDT_Folder#moveToNewParent} instead).
   *
   * @param folderID       the ID of the destination folder record
   * @param confirm        if true, prompts the user before overwriting an existing file
   * @param changeFilename if true, uses {@code newName} as the filename; otherwise keeps the original name
   * @param newName        the new filename (only used if {@code changeFilename} is true)
   * @return true if the move succeeded, false if the user cancelled or an error occurred
   */
  public boolean moveToFolder(int folderID, boolean confirm, boolean changeFilename, String newName) throws IOException, HDB_InternalError
  {
    if ((folderID == -1) || (db.folders.getByID(folderID) == null))
      throw new HDB_InternalError(77392);

    FilePath srcFilePath = filePath();
    HDT_Folder newFolder = db.folders.getByID(folderID);

    if (srcFilePath.isDirectory())
      throw new HDB_InternalError(77393);

    Set<HyperPath> set = getHyperPathSetForFilePath(srcFilePath);

    FilePath destFilePath = newFolder.filePath().resolve(changeFilename ? FilePath.of(newName) : srcFilePath.getNameOnly());

    if (srcFilePath.equals(destFilePath)) return true;

    if (srcFilePath.moveTo(destFilePath, confirm) == false) return false;

    set.forEach(hyperPath -> hyperPath.assign(db.folders.getByID(folderID), destFilePath.getNameOnly()));

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Update this HyperPath's parent folder and/or filename. For file records, this updates
   * the record's folder pointer and filename after a physical move or rename has already
   * occurred. For folder records, this additionally triggers
   * {@link FilePathRegistry#onSubtreeMoved} to re-key all descendant HyperPath associations
   * in the registry under the new directory path.
   * <p>
   * This method does NOT perform the physical filesystem move; that must be done beforehand
   * (e.g., via {@link FilePath#filesMove}). It also does not evict the old path from the
   * registry for directories, because {@code onSubtreeMoved()} needs the old entries still
   * present in order to collect and re-key them.
   *
   * @param parentFolder the new parent folder record (or the same folder for a rename)
   * @param nameOnly     the new leaf filename (directory name for folder records)
   */
  public void assign(HDT_Folder parentFolder, FilePath nameOnly)
  {
    if (FilePath.isEmpty(fileName) && FilePath.isEmpty(nameOnly)) return;

    if ((FilePath.isEmpty(fileName) == false) && (FilePath.isEmpty(nameOnly) == false))
      if ((parentFolder() == parentFolder) && fileName.getNameOnly().equals(nameOnly.getNameOnly()))
        return;

    FilePath oldFilePath = filePath();

    assignInternal(parentFolder, nameOnly);
    if (record != null) record.modifyNow();

    rekeyDescendantsIfMoved(oldFilePath);

    notifyIfNoLongerInUse(oldFilePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void assignInternal(HDT_Folder parentFolder, FilePath nameOnly)
  {
    // Unregister while the folder pointer still gives the old path. Once the pointer has changed,
    // filePath() combines the new folder with the old name, so the unregistering in assignNameInternal
    // removes nothing when the folder changes

    unregisterCurrentPath();

    if (folderPtr == null)
    {
      if (record != null)
        internalErrorPopup(83902);

      folder = parentFolder;
    }
    else
      folderPtr.set(parentFolder);

    assignNameInternal(nameOnly);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void assignNameInternal(FilePath newFileName)
  {
    // During load (registryAccessor null): just set fileName, no registry interaction.
    // After load (registryAccessor set): update registry associations and remove duplicates.

    unregisterCurrentPath();

    // Store filenames in canonical NFC form. Composition (NFC vs NFD) is an OS/filesystem
    // presentation artifact (macOS reports NFD on read, Windows/NTFS reports NFC), never a
    // meaningful distinction; canonicalizing here keeps the stored name stable across synced
    // machines and lets a database polluted with NFD names converge to NFC on the next save.

    fileName = FilePath.isEmpty(newFileName) ? null : FilePath.of(toNFC(newFileName.getNameOnly().toString()));

    if (record != null)
      record.updateSortKey();

    if (FilePath.isEmpty(fileName))
      return;

    registerCurrentPath();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Remove this HyperPath's association with the path it currently resolves to. The path comes
   * from the folder pointer and the filename as they stand, so call this before changing either
   * (as {@link HDI_OnlinePath} does around a folder change made through the relation). Does
   * nothing during load, when the registry is not yet set.
   *
   * @return the path the association was removed from, or {@code null} if there was none to remove
   */
  FilePath unregisterCurrentPath()
  {
    if ((registryAccessor == null) || FilePath.isEmpty(fileName)) return null;

    FilePath oldPath = filePath();
    if (FilePath.isEmpty(oldPath)) return null;

    registryAccessor.removeHyperPath(oldPath, this);
    return oldPath;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Associate this HyperPath with the path it currently resolves to, and remove from that path any
   * other HyperPath in the same parent folder (a duplicate; for this to work, folder records have
   * to be brought online first). Call this after changing the folder pointer or the filename. Does
   * nothing during load, when the registry is not yet set.
   */
  void registerCurrentPath()
  {
    if (registryAccessor == null) return;

    FilePath newPath = filePath();
    if (FilePath.isEmpty(newPath)) return;

    registryAccessor.addHyperPath(newPath, this);

    HDT_Folder parent = parentFolder();

    registryAccessor.getHyperPaths(newPath).forEach(other ->
    {
      if ((other == this) || other.isEmpty()) return;

      HDT_Folder otherParent = other.parentFolder();
      if ((otherParent != null) && (parent == otherParent))
        registryAccessor.removeHyperPath(newPath, other);
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * After a folder record's path has changed, re-key the registry associations of everything
   * under it, whose paths changed along with it ({@link FilePathRegistry#onSubtreeMoved}). The
   * folder record's own association is handled by {@link #unregisterCurrentPath} and
   * {@link #registerCurrentPath}. Does nothing for other records, when the path is unchanged, or
   * during load.
   *
   * @param oldFilePath the folder's path before the change
   */
  void rekeyDescendantsIfMoved(FilePath oldFilePath)
  {
    if ((registryAccessor == null) || ((record instanceof HDT_Folder) == false) || FilePath.isEmpty(oldFilePath))
      return;

    FilePath newFilePath = filePath();
    if ((FilePath.isEmpty(newFilePath) == false) && (oldFilePath.equals(newFilePath) == false))
      registryAccessor.onSubtreeMoved(oldFilePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Build a human-readable summary of the database records associated with this path's file or
   * folder, formatted as semicolon-separated entries of the form {@code "Type: Name"}.
   * <p>
   * This string serves two purposes in the application:
   * <ol>
   *   <li><b>Display</b>: It populates the "Record(s)" column in the FileManager table,
   *       giving the user a quick view of which database records reference a given file or
   *       folder (e.g. {@code "Person: Smith, John; Work: Some Title"}).</li>
   *   <li><b>"In use" determination</b>: {@link #isInUseByRecords()} uses the same logic with
   *       a lower limit to short-circuit after finding the first association.</li>
   * </ol>
   * <p>
   * The string is assembled in two parts:
   * <ul>
   *   <li>For person and misc-file records, all same-type records sharing this exact file path
   *       are listed (since multiple persons or misc-file records can reference the same
   *       physical file).</li>
   *   <li>Then, related records (both subject-side and object-side relations) are appended via
   *       {@link org.hypernomicon.model.AbstractHyperDB#getRelatives getRelatives}, up to the
   *       specified limit.</li>
   * </ul>
   * For folders with no direct associations, if any child folder is in use by records, the string
   * {@code "(Subfolders have associated records)"} is returned instead. This check is indirectly
   * recursive: each child's {@link #isInUseByRecords()} calls {@code getRecordsString()}, which
   * in turn checks its own children, so the entire subtree is considered.
   *
   * @return A semicolon-separated description of associated records, or an empty string if none
   */
  public String getRecordsString()
  {
    return getRecordsString(10);
  }

//---------------------------------------------------------------------------

  private String getRecordsString(int maxRelatives)
  {
    if (getRecord() == null) return "";

    StringBuilder val = new StringBuilder();

    RecordType recordType = getRecordType();

    switch (recordType)
    {
      case hdtPerson : case hdtMiscFile :

        getHyperPathSetForFilePath(filePath()).forEach(hyperPath ->
        {
          if (hyperPath.getRecordType() != recordType) return;

          if (val.isEmpty() == false) val.append("; ");
          val.append(getTypeName(recordType)).append(": ").append(hyperPath.getRecord().defaultChoiceText());
        });

        break;

      default :

        break;
    }

    LinkedHashSet<HDT_Record> set = new LinkedHashSet<>();
    db.getRelatives(getRecord(), set, maxRelatives, false);

    set.forEach(relative ->
    {
      if (val.isEmpty() == false) val.append("; ");
      val.append(getTypeName(relative.getType())).append(": ").append(relative.defaultChoiceText());
    });

    if (val.isEmpty() && (getRecordType() == hdtFolder))
    {
      // Snapshot the child list: this runs during table-cell layout and the
      // recursion below holds each level's iterator open across the whole
      // subtree walk, so a relation change landing mid-walk would throw
      // ConcurrentModificationException from a live HyperSubjList iterator.
      // (Same defensive copy as HDT_Folder.deleteFolderRecordTree.)

      if (List.copyOf(((HDT_Folder) getRecord()).childFolders).stream().anyMatch(subFolder -> subFolder.getPath().isInUseByRecords()))
        return "(Subfolders have associated records)";
    }

    return val.toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns true if {@link #getRecordsString()} returns non-empty, or this is the path for a DB special folder.
   * @return The return value just described
   */
  public boolean isInUse()
  {
    return isInUseByRecords() || ((getRecordType() == hdtFolder) && ((HDT_Folder) getRecord()).isSpecial(true));
  }

  /**
   * Returns true if this path has associated database records. Uses
   * {@link #getRecordsString(int) getRecordsString(1)} to short-circuit
   * after finding the first relative.
   * @return The return value just described
   */
  public boolean isInUseByRecords()
  {
    return strNotNullOrEmpty(getRecordsString(1));
  }

  /**
   * Returns true if non-null and either {@link #getRecordsString()} returns non-empty, or this is the path for a DB special folder.
   * @return The return value just described
   */
  public static boolean isInUse(HyperPath hyperPath)
  {
    return (hyperPath != null) && hyperPath.isInUse();
  }

  /**
   * Returns true if non-null and {@link #isInUseByRecords()} returns true.
   * @return The return value just described
   */
  public static boolean isInUseByRecords(HyperPath hyperPath)
  {
    return (hyperPath != null) && hyperPath.isInUseByRecords();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Rename a file on disk and update all HyperPath instances that reference it. If the file
   * has associated HyperPath records, delegates to {@link #moveToFolder} (which handles the
   * physical rename via {@link FilePath#filesMove} and updates the record associations). If
   * the file has no HyperPath records, delegates directly to {@link FilePath#renameTo}.
   * Either way, never replaces anything (see {@link FilePath#checkNewNameNotTaken}).
   *
   * @param filePath   the current file path
   * @param newNameStr the new filename (leaf name only)
   * @return true if the rename succeeded
   * @throws java.nio.file.FileAlreadyExistsException if another file or folder already has the new name
   */
  public static boolean renameFile(FilePath filePath, String newNameStr) throws IOException, HDB_InternalError
  {
    Set<HyperPath> set = getHyperPathSetForFilePath(filePath);

    if (set.isEmpty())
      return filePath.renameTo(newNameStr);

    filePath.checkNewNameNotTaken(newNameStr);  // moveToFolder replaces a file already at the destination

    for (HyperPath hyperPath : set)
      if (hyperPath.moveToFolder(hyperPath.parentFolder().getID(), false, true, newNameStr) == false)
        return false;

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Register all HyperPath instances from all record types in the {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry}.
   * <p>
   * Called once during database load, after {@code bringAllRecordsOnline()} completes and the
   * registry has been populated with filesystem paths via {@link org.hypernomicon.util.file.FilePathRegistry#populate(FilePath) FilePathRegistry.populate(FilePath)}.
   * At this point all records have their filenames assigned and all parent folder chains are
   * fully resolved, so {@link #filePath()} returns correct full paths.
   * <p>
   * Also performs duplicate detection: if two HyperPath instances in the same parent folder
   * resolve to the same full path, the duplicate is removed from the registry.
   */
  private static void registerAllHyperPaths()
  {
    // Register all record types that own a HyperPath directly

    for (HDT_Folder folder : db.folders)
    {
      HyperPath hyperPath = folder.getPath();
      if (hyperPath.isNotEmpty())
        hyperPath.registerAndDeduplicate();
    }

    for (HDT_WorkFile workFile : db.workFiles)
    {
      HyperPath hyperPath = workFile.getPath();
      if (hyperPath.isNotEmpty())
        hyperPath.registerAndDeduplicate();
    }

    for (HDT_MiscFile miscFile : db.miscFiles)
    {
      HyperPath hyperPath = miscFile.getPath();
      if (hyperPath.isNotEmpty())
        hyperPath.registerAndDeduplicate();
    }

    for (HDT_Person person : db.persons)
    {
      HyperPath hyperPath = person.getPath();
      if ((hyperPath != null) && hyperPath.isNotEmpty())
        hyperPath.registerAndDeduplicate();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void registerAndDeduplicate()
  {
    if (reconcileFilenameToDisk())
      return;  // the correction already registered and deduplicated the path via assignNameInternal

    registerCurrentPath();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If this HyperPath's stored filename differs from the actual on-disk filename only by case or
   * Unicode composition, correct the record's stored filename to match the file on disk and return
   * {@code true}.
   * <p>
   * This repairs record-to-file associations that drift when a filename's case (or composition) is
   * changed in a way a case-insensitive filesystem (e.g. Windows) silently tolerates: the stored name
   * keeps resolving there, but once the database is opened on a case-sensitive filesystem (e.g. Linux)
   * the mis-cased name resolves to nothing, so search hits show as unassociated and the file cannot be
   * opened via the record. Correcting on every platform keeps the stored name matching disk, so a
   * database synced across machines stays consistent.
   * <p>
   * The disk is the source of truth; the file is never renamed. Only genuine case/normalization
   * drift is corrected; an exact match, an arbitrary resolution difference (8.3 short name, symlink
   * target), an ambiguous parent folder, or a genuinely-missing file are all left untouched.
   * Applies to work-file and misc-file records only.
   *
   * @return {@code true} if a correction was made, in which case {@link #assignNameInternal} has
   *         already registered and deduplicated the corrected path
   */
  private boolean reconcileFilenameToDisk()
  {
    RecordType type = getRecordType();
    if ((type != hdtWorkFile) && (type != hdtMiscFile)) return false;

    if (record == null) return false;

    FilePath storedName = getFileName();
    if (FilePath.isEmpty(storedName)) return false;

    FilePath fullPath = filePath();
    if (FilePath.isEmpty(fullPath)) return false;

    String storedStr = storedName.getNameOnly().toString(),
           realStr   = actualOnDiskName(fullPath, storedStr);

    if ((realStr == null) || realStr.equals(storedStr))
      return false;  // could not determine the real name unambiguously, or it already matches disk

    // Only repair case/normalization drift, never an arbitrary resolution difference (8.3 short
    // names, symlink targets). The directory-scan branch of actualOnDiskName already guarantees a
    // loose match; the resolves-directly branch needs this check.

    if (FilenameRules.normalizeLoose(realStr).equals(FilenameRules.normalizeLoose(storedStr)) == false)
      return false;

    // A pure Unicode-composition difference (NFC vs NFD) is never drift worth repairing: filenames
    // are stored in canonical NFC form and identity comparison is composition-insensitive, so the
    // file already resolves. macOS reports on-disk names in NFD while the database stores NFC, so
    // "correcting" toward the on-disk form would just rewrite the name to a platform-specific
    // composition and ping-pong NFC<->NFD across synced machines. Only a genuine case difference
    // (which a case-sensitive filesystem really does distinguish) is worth correcting here.

    if (toNFC(realStr).equals(toNFC(storedStr)))
      return false;

    // Adopt the disk's casing, kept in canonical NFC form (assignNameInternal also enforces NFC).

    String correctedName = toNFC(realStr);

    System.out.println("Filename reconciliation: corrected file name for record id " + record.getID()
      + ": \"" + storedStr + "\" -> \"" + correctedName + "\" (matched the actual file on disk)");

    assignNameInternal(FilePath.of(correctedName));

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The actual on-disk filename corresponding to this path, or {@code null} if it cannot be
   * determined unambiguously. When the stored path resolves to a real file, the registry's
   * canonical {@link FilePath} already carries the real on-disk case (this is how a case-insensitive
   * filesystem exposes a mis-cased stored name). When it does not resolve, the parent folder is
   * scanned for a single file matching {@code storedStr} case- and Unicode-composition-insensitively.
   */
  private String actualOnDiskName(FilePath fullPath, String storedStr)
  {
    if (fullPath.isFile())
      return fullPath.getNameOnly().toString();

    HDT_Folder parent = parentFolder();
    FilePath folderPath = (parent == null) ? null : parent.filePath();
    if (FilePath.isEmpty(folderPath) || (folderPath.isDirectory() == false)) return null;

    String target = FilenameRules.normalizeLoose(storedStr),
           match  = null;

    try (var stream = Files.newDirectoryStream(folderPath.toPath()))
    {
      for (var child : stream)
      {
        String childName = child.getFileName().toString();

        if (FilenameRules.normalizeLoose(childName).equals(target))
        {
          if (match != null) return null;  // ambiguous: more than one case/normalization variant on disk
          match = childName;
        }
      }
    }
    catch (IOException e) { return null; }

    return match;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

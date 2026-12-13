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

import static org.hypernomicon.Const.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.PopupDialog.DialogResult.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.util.*;
import java.util.function.BinaryOperator;
import java.util.function.UnaryOperator;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import org.hypernomicon.App;
import org.hypernomicon.FolderTreeWatcher;
import org.hypernomicon.bib.*;
import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.bib.auth.BibAuthKeys;
import org.hypernomicon.bib.mendeley.MendeleyWrapper;
import org.hypernomicon.bib.zotero.ZoteroWrapper;
import org.hypernomicon.fts.FullTextIndexer;
import org.hypernomicon.model.Exceptions.*;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.util.PopupRobot;
import org.hypernomicon.util.VersionNumber;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.file.FilePathSet;
import org.hypernomicon.view.HyperFavorites;

import com.google.common.collect.SetMultimap;

//---------------------------------------------------------------------------

/**
 * TestHyperDB is a specialized implementation of AbstractHyperDB used primarily for unit testing
 * and internal Hypernomicon database verification. It initializes from a template database
 * (blank_db.zip) and operates entirely in-memory, ensuring no modifications to persistent storage.
 * After calling TestHyperDB.instance(), the database is opened and online.
 * This class is designed to be non-interactive, making it ideal for automated testing scenarios.
 * <p>
 * <strong>Important:</strong> TestHyperDB provides no real filesystem root. The root path is set
 * to the OS temp directory, but no actual database directories or files are created there. Tests
 * that require real file I/O cannot rely on {@code TestHyperDB} to provide a real filesystem
 * hierarchy. They must arrange their own filesystem state, typically using JUnit 5's
 * {@code @TempDir}.
 * </p>
 * <p>
 * Usage Example:
 * <pre>
 * {@code
 * TestHyperDB db = TestHyperDB.instance();
 * // Perform database operations
 * db.}{@link #closeAndOpen()};
 * </pre>
 * </p>
 * @see #closeAndOpen()
 */
public final class TestHyperDB extends AbstractHyperDB
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private byte[] settingsFileBuffer;
  private final Map<String, UnaryOperator<String>> recordsLoadFilters = new HashMap<>();
  private UnaryOperator<String> settingsLoadFilter;

//---------------------------------------------------------------------------

  private TestHyperDB()
  {
    synchronized(HyperDB.DB_LOCK)
    {
      if (HyperDB.db != null)
        throw new UnsupportedOperationException("Only one database can be instantiated.");

      HyperDB.db = this;
    }
  }

//---------------------------------------------------------------------------

  public static TestHyperDB instance()
  {
    PopupRobot.setActive(true);

    if (HyperDB.db != null)
    {
      if ((HyperDB.db instanceof TestHyperDB) == false)
        throw new AssertionError("HyperDB already exists");

      TestHyperDB testDB = (TestHyperDB) HyperDB.db;

      if (testDB.isOffline())  // e.g. after closeIfOpen(); callers always get a live session
        testDB.open();

      return testDB;
    }

    TestHyperDB db = new TestHyperDB();

    db.open();

    return db;
  }

//---------------------------------------------------------------------------

  @Override protected boolean checkChecksums()        { return true; }
  @Override protected boolean checkDatabaseIdentity() { return true; }

  @Override public void fileNoLongerInUse(FilePath filePath) { }
  @Override public void updateMainTextTemplate(RecordType recordType, String html) { }

  @Override protected void lock() { }
  @Override protected void unlock() { }
  @Override protected void updateFilenameRules() { }
  @Override protected void updateRunningInstancesFile(FilePath newRootFilePath) { }
  @Override protected void saveSourcePathToSystemSettings(String newPathStr) { }
  @Override protected void checkWhetherFoldersExist() { }
  @Override protected void loadMainTextTemplates()    { }

  @Override protected void populateFilePathRegistry() { registryAccessor.populateForTesting(rootFilePath); }

  @Override protected void garbageCollectDatabaseRegistry() { }  // The registry in the real app data folder belongs to the user's own databases

  @Override public FilePath getRequestMessageFilePath (boolean useAppPrefs) { return FilePath.of(""); }
  @Override public FilePath getResponseMessageFilePath(boolean useAppPrefs) { return FilePath.of(""); }
  @Override public FilePath getLockFilePath           (boolean useAppPrefs) { return FilePath.of(""); }

  @Override public FilePath extPath()                                { return null; }

  @Override public String getLockOwner()                             { return null; }
  @Override public String getOtherLockOwner()                        { return null; }
  @Override public String getMainTextTemplate(RecordType recordType) { return null; }

  @Override protected FolderTreeWatcher getFolderTreeWatcher()       { return null; }
  @Override public FullTextIndexer getFullTextIndexer()              { return null; }

  @Override MentionsIndex createMentionsIndex(List<Runnable> completeHandlers) { return new MentionsIndex(completeHandlers, false); }

  /**
   * Links the offline wrapper that {@link #linkBibLibrary(LibraryType, String)} links, in place
   * of the real one, when the database settings being loaded (see {@link #setSettingsLoadFilter})
   * name a reference manager library: the real wrapper would read the keyring and the library file.
   */
  @Override protected void loadBibLibrary(LibraryType libType, BibAuthKeys authKeys, String userID, String userName) throws HyperDataException
  {
    linkBibLibrary(libType, userID);
  }

  /**
   * The checksum recorded for the reference manager library file, as the integrity manifest
   * would record it at the next save; {@code null} when no such file has been loaded or saved.
   */
  public String getBibChecksum() { return xmlChecksums.get(BIB_FILE_NAME); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Registers a filter that transforms the text of a record XML file during
   * {@link #loadFromXMLFiles}. The bytes read from the zip are decoded with
   * {@link AbstractHyperDB#XML_FILES_CHARSET}, passed through the filter, and
   * encoded again before they reach {@code loadFromXMLStream}, allowing tests
   * to simulate corrupted or modified record files.
   *
   * @param fileName the leaf filename to intercept (e.g. "People.xml"),
   *                 or {@code null} to clear all record filters
   * @param filter   a function that transforms the original text, or
   *                 {@code null} to remove the filter for {@code fileName}
   * @throws IllegalArgumentException if {@code fileName} is not {@code null}
   *         and does not match any known record XML filename
   */
  public void setRecordsLoadFilter(String fileName, UnaryOperator<String> filter)
  {
    if (fileName == null)
      recordsLoadFilters.clear();
    else
    {
      if (recordXMLFileNames().noneMatch(fileName::equals))
        throw new IllegalArgumentException("Not a record XML filename: " + fileName);

      if (filter == null)
        recordsLoadFilters.remove(fileName);
      else
        recordsLoadFilters.put(fileName, filter);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Registers a filter that transforms the text of Settings.xml during
   * {@link #readSettings}. The bytes read from the zip are decoded with
   * {@link AbstractHyperDB#XML_FILES_CHARSET}, passed through the filter, and
   * encoded again before they reach {@code readSettingsFromStream}, allowing
   * tests to simulate modified settings (e.g. missing integrity checksums).
   *
   * @param filter a function that transforms the original text, or
   *               {@code null} to clear the filter
   */
  public void setSettingsLoadFilter(UnaryOperator<String> filter)
  {
    settingsLoadFilter = filter;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Applies a load filter to the text of a file's bytes and encodes the result the same way.
   * Decoding well-formed input and encoding it again with the same charset is lossless, so
   * the bytes the loader sees differ from the originals only where the filter edited the text.
   */
  private static byte[] applyLoadFilter(UnaryOperator<String> filter, byte[] bytes)
  {
    return filter.apply(new String(bytes, XML_FILES_CHARSET)).getBytes(XML_FILES_CHARSET);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public boolean saveAllToPersistentStorage(HyperFavorites favorites)
  {
    throw new UnsupportedOperationException("Save");
  }

  @Override public void linkBibLibrary(LibraryType libType, BibAuthKeys authKeys, String userID, String userName)
  {
    throw new UnsupportedOperationException("Link to reference manager");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean loadFromXMLFiles(List<FilePath> xmlFileList, boolean creatingNew, EnumMap<RecordType, VersionNumber> recordTypeToDataVersion, SetMultimap<Integer, Integer> workIDtoInvIDs)
  {
    FilePathSet xmlFilePathSet = new FilePathSet(xmlFileList);
    FilePath settingsFilePath = xmlPath(SETTINGS_FILE_NAME);

    try (ZipInputStream zis = new ZipInputStream(App.class.getResourceAsStream(BLANK_DB_RESOURCE_NAME)))
    {
      ZipEntry entry;

      while ((entry = zis.getNextEntry()) != null)
      {
        if (entry.isDirectory() == false)
        {
          FilePath filePath = rootFilePath.resolve(FilePath.of(entry.getName()));

          if (xmlFilePathSet.contains(filePath))
          {
            byte[] bytes = zis.readAllBytes();
            String leafName = filePath.getNameOnly().toString();

            UnaryOperator<String> filter = recordsLoadFilters.get(leafName);
            if (filter != null)
              bytes = applyLoadFilter(filter, bytes);

            loadFromXMLStream(creatingNew, new ByteArrayInputStream(bytes), recordTypeToDataVersion, workIDtoInvIDs, entry.getName(), leafName, bytes.length, null);
          }
          else if (settingsFilePath.equals(filePath))
            settingsFileBuffer = zis.readAllBytes();
        }
      }
    }
    catch (CancelledTaskException e)
    {
      throw newAssertionError(e);
    }
    catch (IOException | HyperDataException e)
    {
      errorPopup("Unable to load database. Reason: " + getThrowableMessage(e));
      return false;
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void readSettings() throws HyperDataException
  {
    if (settingsFileBuffer == null)
    {
      throw new HyperDataException("Unable to read database settings: " + SETTINGS_FILE_NAME + " not found.");
    }

    byte[] bytes = settingsLoadFilter != null ? applyLoadFilter(settingsLoadFilter, settingsFileBuffer) : settingsFileBuffer;

    readSettingsFromStream(new ByteArrayInputStream(bytes));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean bringAllRecordsOnline()
  {
    try
    {
      bringAllDatasetsOnline(null);
    }
    catch (CancelledTaskException e)
    {
      throw newAssertionError(e);
    }
    catch (HyperDataException e)
    {
      errorPopup(e);
      return false;
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void open() { open(tempDir(), true); }

  private void open(FilePath newRootFilePath, boolean creatingNew)
  {
    if (isOnline())
      throw new AssertionError("Already open");

    try
    {
      loadAllFromPersistentStorage(creatingNew, null, newRootFilePath, HDB_DEFAULT_FILENAME);
    }
    catch (HDB_InternalError e)
    {
      throw newAssertionError(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Closes the current in-memory instance of the TestHyperDB and reopens it to ensure a clean state.
   * <p>
   * This method is useful for resetting the database state between different test scenarios.
   *
   * @throws AssertionError if the database is already closed or if an error occurs during closing or reopening.
   */
  public void closeAndOpen() { closeAndOpen(tempDir()); }

  /**
   * Like {@link #closeAndOpen()}, but the reopened session has the given folder as its
   * database root instead of the OS temp directory, so that a test can arrange real files
   * where the database expects them (the XML subfolder, a library file that cannot be
   * written). The load itself still creates nothing there. The folder is the root only
   * until the next reopen.
   *
   * @param newRootFilePath an existing folder, typically a JUnit {@code @TempDir}
   * @throws AssertionError if the database is already closed or if an error occurs during closing or reopening.
   */
  public void closeAndOpen(FilePath newRootFilePath) { closeAndOpen(newRootFilePath, true); }

  /**
   * Like {@link #closeAndOpen()}, but the template is loaded as an existing database rather than as
   * one being created, so that the load's version checks apply to it: with a load filter dating a
   * record file or the settings file, the load warns that saving will upgrade it, as it does for a
   * user's database. The template is at the versions this build saves, so without a filter the
   * session is the same as after {@link #closeAndOpen()}.
   *
   * @throws AssertionError if the database is already closed or if an error occurs during closing or reopening.
   */
  public void closeAndOpenAsExisting() { closeAndOpen(tempDir(), false); }

  private void closeAndOpen(FilePath newRootFilePath, boolean creatingNew)
  {
    if (isOffline())
      throw new AssertionError("Already closed");

    try
    {
      close(null);
    }
    catch (HDB_UnrecoverableInternalError e)
    {
      throw newAssertionError(e);
    }

    open(newRootFilePath, creatingNew);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Saves the records to XML in memory, hands each record file's name and text to {@code tamper}, and
   * reopens the database from what it returns, past the integrity-checksum prompt that the changed
   * files raise. With the identity function this reloads the session as saved, so that the records'
   * saved copies are the ones a load reads from the files rather than the ones a save keeps. A tamper
   * that edits one file lets a test load a set of files that are out of sync with one another, as a
   * sync that copied only some of them, or one file restored from a backup, leaves them.
   *
   * @param tamper takes a record XML file's name and text and returns the text to load
   * @throws AssertionError if the database is closed, the XML cannot be built or the reload fails
   */
  public void saveAndReopen(BinaryOperator<String> tamper)
  {
    RecordsXML xml;

    try
    {
      xml = buildRecordsXML(null);
    }
    catch (HDB_InternalError | CancelledTaskException e)
    {
      throw newAssertionError(e);
    }

    try
    {
      // Inside the try, so that a tamper that throws does not leave the filters already set in place for the next load

      for (int ndx = 0; ndx < xml.fileNames().size(); ndx++)
      {
        String content = tamper.apply(xml.fileNames().get(ndx), xml.contents().get(ndx).toString());
        setRecordsLoadFilter(xml.fileNames().get(ndx), _ -> content);
      }

      PopupRobot.setDefaultResponse(mrYes);  // Continue past the integrity-checksum prompt, since the files no longer match the manifest

      closeAndOpen();
    }
    finally
    {
      PopupRobot.setDefaultResponse(mrOk);
      setRecordsLoadFilter(null, null);
    }

    if (isOffline())
      throw new AssertionError("Reload failed: " + PopupRobot.getLastMessage());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Close the singleton's session if it is currently online, deactivating the
   * {@link org.hypernomicon.util.file.FilePathRegistry FilePathRegistry} with it.
   * <p>
   * For test classes that activate the registry for their own root (via
   * {@code populateForTesting}), which the registry refuses while a session is
   * online. A later call to {@link #instance()} transparently reopens the database.
   */
  public static void closeIfOpen()
  {
    if ((HyperDB.db instanceof TestHyperDB testDB) && testDB.isOnline())
    {
      try
      {
        testDB.close(null);
      }
      catch (HDB_UnrecoverableInternalError e)
      {
        throw newAssertionError(e);
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Links an offline wrapper of the given type that holds no entries: the state of a database just linked to
   * a reference manager, before its first sync. See {@link #linkBibLibrary(LibraryType, String, FilePath)} to
   * start from a library file instead.
   */
  public <T extends LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection>> T linkBibLibrary(LibraryType libType, String userID) throws HyperDataException
  {
    T libWrapper = createOfflineWrapper(libType, userID);

    if (libType == LibraryType.ltZotero)
      ZoteroWrapper.initTemplatesForTesting();  // as loading a library file would have; entries cannot be created without the templates

    linkBibLibraryForUnitTest(libWrapper);

    return libWrapper;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Links an offline wrapper of the given type that holds the entries, trash and collections of the given
   * library file, read as the real wrapper reads the file at load (which, for a Zotero library, initializes
   * the templates as well). The read leaves the file as it is; a save writes it.
   */
  public <T extends LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection>> T linkBibLibrary(LibraryType libType, String userID, FilePath libraryFilePath) throws HyperDataException
  {
    T libWrapper = createOfflineWrapper(libType, userID);

    libWrapper.loadLibraryFileForTesting(libraryFilePath);

    linkBibLibraryForUnitTest(libWrapper);

    return libWrapper;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("unchecked")
  private <T extends LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection>> T createOfflineWrapper(LibraryType libType, String userID) throws HyperDataException
  {
    assertThatThisIsUnitTestThread();

    if (bibLibraryIsLinked())
      unlinkBibLibrary();

    return switch (libType)
    {
      case ltZotero   -> (T) ZoteroWrapper  .createForTesting();
      case ltMendeley -> (T) MendeleyWrapper.createForTesting(userID);
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void unlinkBibLibrary()
  {
    unlinkBibLibraryForUnitTest();

    works.forEach(work -> work.setBibEntryKey(""));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates a new {@link HDT_Work} record populated from the fields of the given
   * reference manager {@link BibEntry}. This method is intended exclusively for
   * unit tests running against {@link TestHyperDB}, and will assert that it is
   * invoked by a unit test.
   *
   * <p>The returned work record is initialized as a blank {@code hdtWork} record
   * and then populated as follows:
   * <ul>
   *   <li>All bibliographic fields from the supplied {@code BibEntry} are copied
   *       into the work's {@linkplain HDT_Work#getBibData() bibliographic data}.</li>
   *   <li>Each normalized author in the entry is converted into a
   *       {@link RecordAuthor} and added to the work's author list, preserving
   *       editor/translator flags.</li>
   *   <li>The work becomes assigned as the work record for the supplied entry.</li>
   * </ul>
   *
   * @param entry the bibliographic entry from which to construct the work record;
   *              must not be {@code null}
   * @return a newly created {@link HDT_Work} populated from the given entry
   */
  public HDT_Work createWorkForEntry(BibEntry<?, ?> entry)
  {
    assertThatThisIsUnitTestThread();

    HDT_Work work = createNewBlankRecord(RecordType.hdtWork);

    work.getBibData().copyAllFieldsFrom(entry, false, false);

    entry.getAuthors().normalizedList(false).forEach(bibAuthor ->
      work.getAuthors().add(new RecordAuthor(work, bibAuthor.getName(), bibAuthor.getRoles(), Ternary.Unset)));

    work.setBibEntryKey(entry.getKey());

    return work;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

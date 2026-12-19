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

import static org.hypernomicon.DatabaseRegistry.*;

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.nio.file.attribute.FileTime;
import java.time.LocalDate;
import java.time.ZoneId;
import java.util.Map;

import org.hypernomicon.fts.DatabaseSketch;
import org.hypernomicon.model.AbstractHyperDB;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

import org.junit.jupiter.api.*;
import org.junit.jupiter.api.io.TempDir;

//---------------------------------------------------------------------------

/**
 * Tests for {@link DatabaseRegistry}: which entries and full-text index folders garbage
 * collection keeps. The app data folder is redirected to a temporary folder, so the
 * registry of the user's own databases is never read or written.
 */
class DatabaseRegistryTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @TempDir
  Path tempDir;

  private static final String CURRENT_ID = "currentDB",
                              OTHER_ID   = "otherDB";

//---------------------------------------------------------------------------

  @BeforeEach
  void setUp() { setAppDataDirForTesting(FilePath.of(tempDir.resolve("appData"))); }

  @AfterEach
  void tearDown() { setAppDataDirForTesting(null); }

//---------------------------------------------------------------------------

  /**
   * A database that cannot be found, as on a drive that is not connected, keeps its entry,
   * its index folder and its exclusion lists for the whole retention period.
   */
  @Test
  void databaseNotFound_keptWithItsIndexForTheRetentionPeriod() throws IOException
  {
    FilePath root = FilePath.of(tempDir.resolve("disconnectedDrive").resolve("db"));

    registerDatabase(OTHER_ID, root);
    FilePath exclusions = writeIndexFile(OTHER_ID, "exclusions.json");

    garbageCollect(CURRENT_ID, LocalDate.now().plusDays(DAYS_KEPT_AFTER_LAST_FOUND));

    assertEquals(root, findByDBID(OTHER_ID));
    assertTrue(exclusions.exists(), "The exclusion lists of a database that cannot be found should be kept.");
  }

//---------------------------------------------------------------------------

  /**
   * Once the retention period has passed, the entry is pruned and its index folder deleted,
   * even when the folder's files look recent, as they do after the app data folder is copied
   * to another computer.
   */
  @Test
  void databaseNotFound_prunedWithItsIndexAfterTheRetentionPeriod() throws IOException
  {
    LocalDate collectionDay = LocalDate.now().plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 1);

    registerDatabase(OTHER_ID, FilePath.of(tempDir.resolve("deletedDB")));
    FilePath sketch = writeIndexFile(OTHER_ID, DatabaseSketch.FILE_NAME);
    setLastModified(sketch, collectionDay);

    garbageCollect(CURRENT_ID, collectionDay);

    assertNull(findByDBID(OTHER_ID));
    assertFalse(sketch.getDirOnly().exists(), "The index folder of a pruned entry should be deleted.");
  }

//---------------------------------------------------------------------------

  /**
   * A collection that finds the database starts its retention period over, so it is counted
   * from the last day the database was found, not from the day it was registered.
   */
  @Test
  void databaseFound_retentionPeriodCountsFromTheLastDayItWasFound() throws IOException
  {
    FilePath root = createDatabaseRoot("movedDB");
    LocalDate foundDay = LocalDate.now().plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 100);

    registerDatabase(OTHER_ID, root);
    garbageCollect(CURRENT_ID, foundDay);

    Files.move(root.toPath(), tempDir.resolve("movedDB-elsewhere"));

    garbageCollect(CURRENT_ID, foundDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND));
    assertEquals(root, findByDBID(OTHER_ID), "The entry should be kept for the retention period after the day it was found.");

    garbageCollect(CURRENT_ID, foundDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 1));
    assertNull(findByDBID(OTHER_ID));
  }

//---------------------------------------------------------------------------

  /**
   * An entry written by a version that did not record when its database was last found
   * starts its retention period at the first collection, instead of being pruned at once.
   */
  @Test
  void entryWithoutLastFound_retentionPeriodStartsAtTheFirstCollection() throws IOException
  {
    FilePath root = FilePath.of(tempDir.resolve("disconnectedDrive").resolve("db"));
    LocalDate firstDay = LocalDate.now();

    writeRegistryFile(Map.of(OTHER_ID, root));

    garbageCollect(CURRENT_ID, firstDay);
    assertEquals(root, findByDBID(OTHER_ID), "An entry without a last-found day should not be pruned at once.");

    garbageCollect(CURRENT_ID, firstDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND));
    assertEquals(root, findByDBID(OTHER_ID));

    garbageCollect(CURRENT_ID, firstDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 1));
    assertNull(findByDBID(OTHER_ID));
  }

//---------------------------------------------------------------------------

  /**
   * An index folder with no registry entry is kept until its database has gone unopened for
   * the retention period, counted from the day its sketch was last written. The current
   * database's folder is kept even when it has no entry and an old sketch.
   */
  @Test
  void indexFolderWithoutEntry_keptUntilItsDatabaseHasGoneUnopenedForTheRetentionPeriod() throws IOException
  {
    LocalDate openedDay = LocalDate.now().minusDays(10);

    FilePath orphanSketch  = writeIndexFile("orphanDB", DatabaseSketch.FILE_NAME),
             currentSketch = writeIndexFile(CURRENT_ID, DatabaseSketch.FILE_NAME);

    setLastModified(orphanSketch, openedDay);
    setLastModified(currentSketch, openedDay);

    garbageCollect(CURRENT_ID, openedDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND));
    assertTrue(orphanSketch.exists(), "The folder should be kept for the retention period after its database was last opened.");

    garbageCollect(CURRENT_ID, openedDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 1));
    assertFalse(orphanSketch.getDirOnly().exists());
    assertTrue(currentSketch.exists(), "The current database's index folder should never be deleted.");
  }

//---------------------------------------------------------------------------

  /**
   * The sketch's time decides when there is a sketch, and the folder's own time when there
   * is none.
   */
  @Test
  void indexFolderWithoutEntry_lastOpenedFromItsSketchElseFromTheFolder() throws IOException
  {
    LocalDate oldDay        = LocalDate.now().minusDays(10),
              collectionDay = oldDay.plusDays(DAYS_KEPT_AFTER_LAST_FOUND + 1);

    FilePath noSketch     = writeIndexFile("noSketchDB", "exclusions.json"),
             recentSketch = writeIndexFile("recentSketchDB", DatabaseSketch.FILE_NAME);

    setLastModified(recentSketch, collectionDay);
    setLastModified(noSketch.getDirOnly(), oldDay);
    setLastModified(recentSketch.getDirOnly(), oldDay);

    garbageCollect(CURRENT_ID, collectionDay);

    assertFalse(noSketch.getDirOnly().exists(), "A folder with no sketch should be judged by its own time.");
    assertTrue(recentSketch.exists(), "A folder with a recent sketch should be kept, however old the folder's own time.");
  }

//---------------------------------------------------------------------------

  /**
   * When the registry file is lost, loading a database writes a new one with only that
   * database's entry. The other databases' index folders are kept, and reopening one of them
   * registers it again with its index and exclusion lists as they were.
   */
  @Test
  void lostRegistryFile_indexFoldersKeptAndFoundAgainWhenReopened() throws IOException
  {
    FilePath otherRoot = createDatabaseRoot("otherDB");

    registerDatabase(OTHER_ID, otherRoot);
    writeIndexFile(OTHER_ID, DatabaseSketch.FILE_NAME);
    FilePath exclusions = writeIndexFile(OTHER_ID, "exclusions.json");

    Files.delete(tempDir.resolve("appData").resolve("databases.json"));

    registerDatabase(CURRENT_ID, createDatabaseRoot("currentDB"));
    garbageCollect(CURRENT_ID, LocalDate.now());

    assertTrue(exclusions.exists(), "The index folder of a database whose entry was lost should be kept.");
    assertNull(findByDBID(OTHER_ID));

    registerDatabase(OTHER_ID, otherRoot);
    garbageCollect(OTHER_ID, LocalDate.now());

    assertEquals(otherRoot, findByDBID(OTHER_ID));
    assertTrue(exclusions.exists());
  }

//---------------------------------------------------------------------------

  /**
   * A database recreated again and again in the same folder with a new DBID each time, as
   * the transient test database is, keeps only its latest entry and index folder.
   */
  @Test
  void registerDatabase_repeatedlyInOneFolder_keepsOnlyTheLatestIndexFolder() throws IOException
  {
    FilePath root = FilePath.of(tempDir.resolve("transientDB"));

    registerDatabase("firstDB", root);
    FilePath firstSketch = writeIndexFile("firstDB", DatabaseSketch.FILE_NAME);

    registerDatabase("secondDB", root);
    FilePath secondSketch = writeIndexFile("secondDB", DatabaseSketch.FILE_NAME);

    registerDatabase("thirdDB", root);
    FilePath thirdSketch = writeIndexFile("thirdDB", DatabaseSketch.FILE_NAME);

    garbageCollect("thirdDB", LocalDate.now());

    assertNull(findByDBID("firstDB"));
    assertNull(findByDBID("secondDB"));
    assertEquals(root, findByDBID("thirdDB"));

    assertFalse(firstSketch.getDirOnly().exists(), "A replaced database's index folder should be deleted when it is replaced.");
    assertFalse(secondSketch.getDirOnly().exists(), "A replaced database's index folder should be deleted when it is replaced.");
    assertTrue(thirdSketch.exists());
  }

//---------------------------------------------------------------------------

  /**
   * Of the entries sharing one root folder, as versions before the same-folder check could
   * leave them, those other than the database the folder's settings file names are pruned
   * with their index folders, although a database is found at their root.
   */
  @Test
  void sharedRoot_entriesOtherThanTheSavedDatabasePrunedWithTheirIndexes() throws IOException
  {
    FilePath root = createDatabaseRoot("sharedDB", "liveDB");

    writeRegistryFile(Map.of("replacedDB", root, "liveDB", root));

    FilePath replacedSketch = writeIndexFile("replacedDB", DatabaseSketch.FILE_NAME),
             liveSketch     = writeIndexFile("liveDB", DatabaseSketch.FILE_NAME);

    garbageCollect(CURRENT_ID, LocalDate.now());

    assertNull(findByDBID("replacedDB"));
    assertFalse(replacedSketch.getDirOnly().exists(), "A superseded entry's index folder should be deleted.");
    assertEquals(root, findByDBID("liveDB"));
    assertTrue(liveSketch.exists());
  }

//---------------------------------------------------------------------------

  /**
   * A root folder settles nothing when its settings file has no saved DBID or names none of
   * the entries sharing it. A lone entry is kept even when the folder's saved DBID differs,
   * as it does while a copy opened under a new DBID has not been saved yet.
   */
  @Test
  void sharedRoot_withoutTheSavedDatabaseAmongItsEntries_keepsThemAll() throws IOException
  {
    FilePath unsavedRoot = createDatabaseRoot("unsavedDB", null),
             otherRoot   = createDatabaseRoot("otherDB", "unregisteredDB"),
             copyRoot    = createDatabaseRoot("copyDB", "originalDB");

    writeRegistryFile(Map.of("unsaved1", unsavedRoot, "unsaved2", unsavedRoot,
                             "other1", otherRoot, "other2", otherRoot,
                             "newCopyID", copyRoot));

    garbageCollect(CURRENT_ID, LocalDate.now());

    assertEquals(unsavedRoot, findByDBID("unsaved1"));
    assertEquals(unsavedRoot, findByDBID("unsaved2"));
    assertEquals(otherRoot, findByDBID("other1"));
    assertEquals(otherRoot, findByDBID("other2"));
    assertEquals(copyRoot, findByDBID("newCopyID"));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private FilePath createDatabaseRoot(String name) throws IOException
  {
    return createDatabaseRoot(name, null);
  }

  /**
   * Creates a database root folder whose settings file, in the format the app saves, holds
   * the given DBID, or none if it is null.
   */
  private FilePath createDatabaseRoot(String name, String savedDbID) throws IOException
  {
    String dbIDEntry = (savedDbID == null) ? "" : "<entry key=\"dbID\" value=\"" + savedDbID + "\"/>";

    String settings = """
      <?xml version="1.0" encoding="UTF-8" standalone="no"?>
      <!DOCTYPE preferences SYSTEM "http://java.sun.com/dtd/preferences.dtd">
      <preferences EXTERNAL_XML_VERSION="1.0">
        <root type="user">
          <map/>
          <node name="org">
            <map/>
            <node name="hypernomicon">
              <map/>
              <node name="model">
                <map>
                  <entry key="settingsVersion" value="1.6"/>
                  %s
                </map>
              </node>
            </node>
          </node>
        </root>
      </preferences>
      """.formatted(dbIDEntry);

    FilePath root = FilePath.of(tempDir.resolve(name));
    Files.createDirectories(AbstractHyperDB.settingsFilePath(root).getDirOnly().toPath());
    Files.writeString(AbstractHyperDB.settingsFilePath(root).toPath(), settings, StandardCharsets.UTF_8);
    return root;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Writes the registry file the way versions that did not record when a database was last
   * found wrote it.
   */
  private void writeRegistryFile(Map<String, FilePath> dbIDToRoot) throws IOException
  {
    JsonArray arr = new JsonArray();

    dbIDToRoot.forEach((dbID, root) ->
    {
      JsonObj entryObj = new JsonObj();
      entryObj.put("dbID", dbID);
      entryObj.put("rootPath", root.toString());
      arr.add(entryObj);
    });

    JsonObj rootObj = new JsonObj();
    rootObj.put("databases", arr);

    Files.writeString(Files.createDirectories(tempDir.resolve("appData")).resolve("databases.json"), rootObj.toString(), StandardCharsets.UTF_8);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static FilePath writeIndexFile(String dbID, String fileName) throws IOException
  {
    FilePath file = resolveIndexDir(dbID).resolve(fileName);
    Files.writeString(file.toPath(), "{}");
    return file;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void setLastModified(FilePath path, LocalDate day) throws IOException
  {
    Files.setLastModifiedTime(path.toPath(), FileTime.from(day.atTime(12, 0).atZone(ZoneId.systemDefault()).toInstant()));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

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

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.format.DateTimeParseException;
import java.util.*;

import org.json.simple.parser.ParseException;

import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

import org.hypernomicon.fts.DatabaseSketch;
import org.hypernomicon.model.AbstractHyperDB;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.file.deletion.FileDeletion;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

//---------------------------------------------------------------------------

public final class DatabaseRegistry
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A registry entry: the database's root path, and the last day on which the database was found
   * there ({@code null} for an entry written by a version that did not record that day).
   */
  private record RegisteredDatabase(FilePath rootPath, LocalDate lastFound) { }

//---------------------------------------------------------------------------

  private DatabaseRegistry() { throw new UnsupportedOperationException("Instantiation of utility class is not allowed."); }

//---------------------------------------------------------------------------

  private static final String DATABASES_FILENAME = "databases.json";

  /**
   * How many days an entry is kept after its database was last found at its root path. A database
   * that cannot be found may be on a drive that is not connected, on a network share that is
   * offline, or in a folder that was moved or renamed, so its entry, and with it the database's
   * full-text index and exclusion lists, is not removed as soon as the database is missing.
   */
  static final int DAYS_KEPT_AFTER_LAST_FOUND = 180;

  private static volatile FilePath appDataDirForTesting = null;

//---------------------------------------------------------------------------

  static void setAppDataDirForTesting(FilePath dir) { assertThatThisIsUnitTestThread(); appDataDirForTesting = dir; }

  private static FilePath registryDataDir() { return Objects.requireNonNullElse(appDataDirForTesting, appDataDir()); }
  private static FilePath indexesDir()      { return registryDataDir().resolve("indexes"); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void ensureAppDataDirExists()
  {
    FilePath dir = registryDataDir();
    if (dir.exists() == false)
    {
      try { dir.createDirectories(); }
      catch (IOException e) { logThrowable(e); }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Read and parse the JSON file at {@code filePath}. A missing file is not
   * an error (first-run case) and returns an empty {@link JsonObj}. Any other
   * failure (I/O error or unparseable content) propagates as {@link IOException}
   * so callers can abort destructive operations rather than silently treating
   * the registry as empty.
   */
  private static JsonObj loadJsonFile(FilePath filePath) throws IOException
  {
    if (filePath.exists() == false) return new JsonObj();

    try (Reader reader = new InputStreamReader(new FileInputStream(filePath.toFile()), StandardCharsets.UTF_8))
    {
      return JsonObj.parseJsonObj(reader);
    }
    catch (ParseException e)
    {
      throw new IOException("Unable to parse registry file: " + e.getMessage(), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Load all database entries from {@code databases.json}. Propagates
   * {@link IOException} from {@link #loadJsonFile}; callers should surface
   * the failure and abort destructive operations.
   */
  private static Map<String, RegisteredDatabase> load() throws IOException
  {
    Map<String, RegisteredDatabase> databases = new LinkedHashMap<>();

    JsonArray arr = loadJsonFile(registryDataDir().resolve(DATABASES_FILENAME)).getArray("databases");
    if (arr != null)
    {
      for (int ndx = 0; ndx < arr.size(); ndx++)
      {
        JsonObj entryObj = arr.getObj(ndx);
        String dbID = entryObj.getStrSafe("dbID");

        if (strNullOrBlank(dbID) == false)
          databases.put(dbID, new RegisteredDatabase(FilePath.of(entryObj.getStrSafe("rootPath")), parseLastFound(entryObj.getStrSafe("lastFound"))));
      }
    }

    return databases;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Parse an entry's {@code lastFound} value. A missing or unreadable value gives {@code null},
   * which {@link #garbageCollect(String, LocalDate)} treats as found today.
   */
  private static LocalDate parseLastFound(String str)
  {
    if (strNullOrBlank(str)) return null;

    try { return LocalDate.parse(str); }
    catch (DateTimeParseException e) { return null; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void save(Map<String, RegisteredDatabase> databases)
  {
    JsonObj rootObj = new JsonObj();
    JsonArray arr = new JsonArray();

    databases.forEach((dbID, registered) ->
    {
      if (FilePath.isEmpty(registered.rootPath())) return;

      JsonObj entryObj = new JsonObj();
      entryObj.put("dbID", dbID);
      entryObj.put("rootPath", registered.rootPath().toString());

      if (registered.lastFound() != null)
        entryObj.put("lastFound", registered.lastFound().toString());

      arr.add(entryObj);
    });

    rootObj.put("databases", arr);

    ensureAppDataDirExists();

    try
    {
      registryDataDir().resolve(DATABASES_FILENAME).saveCharSequenceAtomically(rootObj.toString(), StandardCharsets.UTF_8);
    }
    catch (IOException e)
    {
      errorPopup("Unable to write to registry file: " + getThrowableMessage(e));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Look up the root path of a known database by its DBID.
   * @param dbID The database identifier to look up
   * @return The registered root path, or {@code null} if no entry exists
   *         (or the registry could not be read; an error popup is shown in
   *         that case)
   */
  public static FilePath findByDBID(String dbID)
  {
    if (strNullOrBlank(dbID)) return null;

    try { return nullSwitch(load().get(dbID), null, RegisteredDatabase::rootPath); }
    catch (IOException e)
    {
      errorPopup("Unable to read registry file: " + getThrowableMessage(e));
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Register or update a database entry in the registry, recording today as the day the
   * database was last found at its root path.
   * <p>
   * A root path holds at most one database, so any other entry registered at the
   * same root path has been superseded: the folder now holds a database with a
   * different DBID (it was created anew there, replaced, or assigned a new DBID).
   * Such entries are removed here, and their index directories deleted. Otherwise
   * {@link #garbageCollect(String)} would prune them only if the folder's settings file
   * names the database it holds, which a database whose DBID has not been saved yet does
   * not, and it keeps an index directory with no entry until its database has gone
   * unopened for the retention period. A database recreated again and again in the same
   * folder, such as the transient test database, therefore keeps only its latest index
   * directory.
   * @param dbID The database identifier
   * @param rootPath The root path of the database
   */
  public static void registerDatabase(String dbID, FilePath rootPath)
  {
    if (strNullOrBlank(dbID)) return;

    Map<String, RegisteredDatabase> databases;

    try { databases = load(); }
    catch (IOException e)
    {
      errorPopup("Unable to read registry file: " + getThrowableMessage(e));
      return;
    }

    List<String> supersededIDs = databases.entrySet().stream()
      .filter(entry -> (entry.getKey().equals(dbID) == false) && entry.getValue().rootPath().equals(rootPath))
      .map(Map.Entry::getKey)
      .toList();

    supersededIDs.forEach(databases::remove);

    databases.put(dbID, new RegisteredDatabase(rootPath, LocalDate.now()));

    save(databases);

    supersededIDs.forEach(supersededID -> deleteIndexDir(indexesDir().resolve(supersededID)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Resolve the index directory for a database, creating it if needed.
   * @param dbID The database identifier
   * @return The index directory path, or null if dbID is blank
   */
  public static FilePath resolveIndexDir(String dbID)
  {
    if (strNullOrBlank(dbID)) return null;

    FilePath indexDir = indexesDir().resolve(dbID);

    if (indexDir.exists() == false)
    {
      try { indexDir.createDirectories(); }
      catch (IOException e) { logThrowable(e); }
    }

    return indexDir;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Garbage-collect the registry: record today as the day each database found at its
   * registered root (where {@code XML/Settings.xml} exists) was last found, remove entries
   * whose databases have not been found for more than {@link #DAYS_KEPT_AFTER_LAST_FOUND}
   * days, and entries superseded at a root folder they share with other entries (see
   * {@link #supersededAtSharedRoots}), deleting their index directories, and delete any index
   * directory that has no entry once its database has gone unopened for the retention period.
   * Skips the currently loaded database in both passes.
   * <p>
   * An index directory with no entry is not deleted sooner because its entry may have been
   * lost with the registry file. Opening the database registers it again, and it finds its
   * index directory, which is named for its DBID, as it left it.
   *
   * @param currentDBID the DBID of the currently loaded database (never removed)
   */
  public static void garbageCollect(String currentDBID)
  {
    garbageCollect(currentDBID, LocalDate.now());
  }

  static void garbageCollect(String currentDBID, LocalDate today)
  {
    Map<String, RegisteredDatabase> databases;

    try { databases = load(); }
    catch (IOException e)
    {
      errorPopup("Unable to read registry file; cleanup aborted: " + getThrowableMessage(e));
      return;
    }

    // First pass: record today for each database found at its root, and prune entries with no
    // root path, entries superseded at a root folder they share with another entry, and entries
    // whose database has not been found for longer than the retention period.

    LocalDate keepIfFoundSince = today.minusDays(DAYS_KEPT_AFTER_LAST_FOUND);
    Set<String> prunedDbIDs = new HashSet<>(),
                supersededDbIDs = supersededAtSharedRoots(databases);
    boolean dirty = false;

    for (Iterator<Map.Entry<String, RegisteredDatabase>> it = databases.entrySet().iterator(); it.hasNext(); )
    {
      Map.Entry<String, RegisteredDatabase> entry = it.next();
      RegisteredDatabase registered = entry.getValue();

      if (entry.getKey().equals(currentDBID)) continue;

      if (FilePath.isEmpty(registered.rootPath()) || supersededDbIDs.contains(entry.getKey()))
      {
        it.remove();
        prunedDbIDs.add(entry.getKey());
      }
      else if ((registered.lastFound() == null) || AbstractHyperDB.settingsFilePath(registered.rootPath()).exists())
      {
        // An entry that does not record when its database was last found starts its retention period today

        if (today.equals(registered.lastFound()) == false)
        {
          entry.setValue(new RegisteredDatabase(registered.rootPath(), today));
          dirty = true;
        }
      }
      else if (registered.lastFound().isBefore(keepIfFoundSince))
      {
        it.remove();
        prunedDbIDs.add(entry.getKey());
      }
    }

    // Second pass: delete the index directories of the entries just pruned, and of databases
    // with no entry that have gone unopened for longer than the retention period.

    if (indexesDir().exists())
    {
      try (var stream = Files.list(indexesDir().toPath()))
      {
        stream.filter(Files::isDirectory).map(FilePath::of).forEach(dir ->
        {
          String dirName = dir.getNameOnly().toString();
          if (dirName.equals(currentDBID) || databases.containsKey(dirName)) return;

          if (prunedDbIDs.contains(dirName) || lastOpenedBefore(dir, keepIfFoundSince))
            deleteIndexDir(dir);
        });
      }
      catch (IOException e) { logThrowable(e); }
    }

    if (dirty || (prunedDbIDs.isEmpty() == false)) save(databases);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The DBIDs of entries that share their root folder with other entries and are not the
   * database the folder holds. When the DBID saved in the folder's settings file belongs to one
   * of the entries sharing the folder, the others have been superseded, as
   * {@link #registerDatabase} finds when that database is next opened. A folder whose settings
   * file names none of them, has no DBID (its database's DBID has not been saved yet), or cannot
   * be read settles nothing.
   * <p>
   * A database opened under a DBID not yet saved (one just assigned to a copy, for example)
   * never shares its folder with another entry, because registering it removed the others, so
   * the index of a database open in another instance is never settled away here.
   */
  private static Set<String> supersededAtSharedRoots(Map<String, RegisteredDatabase> databases)
  {
    Map<FilePath, List<String>> rootToDbIDs = new LinkedHashMap<>();

    databases.forEach((dbID, registered) ->
    {
      if (FilePath.isEmpty(registered.rootPath()) == false)
        rootToDbIDs.computeIfAbsent(registered.rootPath(), _ -> new ArrayList<>()).add(dbID);
    });

    Set<String> superseded = new HashSet<>();

    rootToDbIDs.forEach((rootPath, dbIDs) ->
    {
      if (dbIDs.size() < 2) return;

      String savedDbID;

      try { savedDbID = AbstractHyperDB.readSavedDbID(rootPath); }
      catch (IOException e) { return; }

      if (dbIDs.contains(savedDbID))
        dbIDs.stream().filter(dbID -> dbID.equals(savedDbID) == false).forEach(superseded::add);
    });

    return superseded;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the database whose index directory this is was last opened before the given day:
   * the day its {@link DatabaseSketch#FILE_NAME} was last written, or, with no sketch, the day
   * the directory itself was last modified. A time that cannot be read counts as recent, so the
   * directory is kept.
   */
  private static boolean lastOpenedBefore(FilePath indexDir, LocalDate day)
  {
    FilePath sketchFile = indexDir.resolve(DatabaseSketch.FILE_NAME);

    try
    {
      return LocalDate.ofInstant((sketchFile.exists() ? sketchFile : indexDir).lastModified(), ZoneId.systemDefault()).isBefore(day);
    }
    catch (IOException e)
    {
      return false;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void deleteIndexDir(FilePath indexDir)
  {
    if (indexDir.exists() == false) return;

    FileDeletion.ofDirWithContents(indexDir).nonInteractiveLogErrors().execute();
    System.out.println("Cleaned stale index directory: " + indexDir);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

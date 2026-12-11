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

package org.hypernomicon.bib;

import java.io.IOException;
import java.nio.file.AccessDeniedException;
import java.util.*;
import java.util.function.*;
import java.util.stream.Stream;

import com.google.common.collect.EnumHashBiMap;

import org.hypernomicon.HyperTask;
import org.hypernomicon.bib.auth.BibAuthKeys;
import org.hypernomicon.bib.data.EntryType;
import org.hypernomicon.dialogs.workMerge.MergeWorksDlgCtrlr;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.http.JsonHttpClient;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

import org.json.simple.parser.ParseException;

import static org.hypernomicon.bib.data.EntryType.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

//---------------------------------------------------------------------------

/**
 * Classes that extend this class form a "wrapper" around, and act as Hypernomicon's primary interface with, the
 * actual third-party reference manager's web services, local copy of JSON data, and overall library data model.
 * The corresponding BibEntry-derived class provides the interface to JSON data for individual entries in the
 * library.
 * @param <BibEntry_T> The type of bibliographic entry corresponding with this library
 * @param <BibCollection_T> The type of collection corresponding with this library
 */
public abstract class LibraryWrapper<BibEntry_T extends BibEntry<BibEntry_T, BibCollection_T>, BibCollection_T extends BibCollection>
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public enum LibraryType
  {
    ltZotero("zotero", "Zotero"),
    ltMendeley("mendeley", "Mendeley");

    LibraryType(String descriptor, String userFriendlyName) { this.descriptor = descriptor; this.userFriendlyName = userFriendlyName; }

    public final String descriptor, userFriendlyName;

    public static LibraryType getByDescriptor(String descriptor)
    {
      return findFirst(EnumSet.allOf(LibraryType.class), type -> type.descriptor.equals(descriptor));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static abstract class SyncTask extends HyperTask
  {
    protected SyncTask(String message)
    {
      super("SyncReferenceLibrary", message, false);
      setShowDialogImmediately(true);
    }

    protected boolean changed = false;
    public boolean getChanged() { return changed; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Finds out whether a sync has anything to do, so that one with nothing to do needs no progress window: first
   * whether any entry has changes made here, which needs no request, then whether the library changed on the
   * server since the last sync. It changes nothing, so it can run while the rest of the program goes on; a sync
   * that has something to do changes entries and the works linked to them, so it runs behind a progress window
   * instead. The entries it looks at, and whatever else a subclass measures the server's answer against, are read
   * when the task is created, on the FX thread.
   */
  public abstract static class RemoteCheckTask extends HyperTask
  {
    private final List<BibEntity> entries;
    private volatile boolean changesFound = false;

    protected RemoteCheckTask(Collection<? extends BibEntity> entries)
    {
      super("CheckReferenceLibrary", "Checking for changes...", false);

      this.entries = List.copyOf(entries);
    }

    /** Asks the server whether the library changed there; calls {@link #setRemoteChangesFound} if it did. */
    protected abstract void checkServer() throws CancelledTaskException, HyperDataException;

    protected final void setRemoteChangesFound() { changesFound = true; }

    /**
     * Whether a sync has something to do: changes made here, or changes on the server that it would bring here.
     * Meaningful only once the task has succeeded. A change it cannot rule out counts as one, so that a sync is
     * never skipped wrongly.
     */
    public final boolean changesFound() { return changesFound; }

    @Override protected final void call() throws CancelledTaskException, HyperDataException
    {
      if (anyEntryHasLocalChanges())
        changesFound = true;
      else
        checkServer();
    }

  //---------------------------------------------------------------------------

    /**
     * Whether any of the entries has changes made here that the server does not have yet. Comparing every field
     * of every entry with its backup copy takes long enough that it would hold up the interface, so it runs on
     * the task's thread while the program goes on. An edit made meanwhile may be missed, and the next sync
     * uploads it; one that clashes with the comparison counts as a change, so that the sync runs rather than
     * being skipped.
     */
    private boolean anyEntryHasLocalChanges() throws CancelledTaskException
    {
      try
      {
        for (BibEntity entry : entries)
        {
          throwExceptionIfCancelled(this);

          if (entry.isSynced() == false)
            return true;
        }
      }
      catch (RuntimeException e)
      {
        logThrowable(e);
        return true;
      }

      return false;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final List<String> keyList = new ArrayList<>();

  protected final Map<String, BibEntry_T> keyToAllEntry = new HashMap<>(), keyToTrashEntry = new HashMap<>();
  protected final Map<String, BibCollection_T> keyToColl = new HashMap<>();

  protected final JsonHttpClient jsonClient = new JsonHttpClient();

  /**
   * The task now talking to the server for this library: a {@link SyncTask}, or the {@link RemoteCheckTask} that
   * comes before one. The server requests stop when it is cancelled.
   */
  protected HyperTask serverTask = null;

  private BiConsumer<String, String> keyChangeHndlr;

  protected boolean didMergeDuringSync = false;

//---------------------------------------------------------------------------

  protected abstract void savePrefs();
  protected abstract String entryFileNode();
  protected abstract String collectionFileNode();
  protected abstract BibAuthKeys getAuthKeys();

  /**
   * Reads the library file into this wrapper the way the real wrapper does at load (see {@code create} in
   * each subclass): the entries, the trash and the collections, the file's checksum, which is recorded with
   * the database, and the library's own preferences. A file that does not exist is the state before the first
   * sync and leaves the wrapper empty.
   */
  protected abstract void loadAllFromJsonFile(FilePath filePath) throws IOException, ParseException, HyperDataException;

  public abstract void enableSyncOnThisComputer(BibAuthKeys authKeys, String userID, String userName, boolean reestablishing) throws HyperDataException;
  public abstract void getProfileInfoFromServer(Consumer<String> successHndlr, Consumer<Throwable> failHndlr);
  public abstract SyncTask createNewSyncTask(String message) throws HyperDataException;
  public abstract RemoteCheckTask createRemoteCheckTask() throws HyperDataException;
  public abstract LibraryType type();
  public abstract EnumHashBiMap<EntryType, String> getEntryTypeMap();
  public abstract String getUserID();
  public abstract String getUserName();

  public final Set<BibEntry_T> getTrash()                { return new LinkedHashSet<>(keyToTrashEntry.values()); }
  public final Set<BibEntry_T> getAllEntries()           { return new LinkedHashSet<>(keyToAllEntry.values()); }
  public final Map<String, BibCollection> getKeyToColl() { return Collections.unmodifiableMap(keyToColl); }

  public String getUserFriendlyName()                    { return type().userFriendlyName; }

  public EntryType parseEntryType(String typeStr)        { return getEntryTypeMap().inverse().getOrDefault(typeStr, etOther); }

  public BibEntry_T getEntryByKey(String key)            { return keyToAllEntry.get(key); }
  public BibEntry_T getEntryByID(int id)                 { return keyToAllEntry.get(keyList.get(id - 1)); }

  final void setKeyChangeHandler(BiConsumer<String, String> hndlr) { keyChangeHndlr = hndlr; }

  protected final <T extends HyperTask> T setServerTask(T task)    { serverTask = task; return task; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected AccessDeniedException newAccessDeniedException()
  {
    return new AccessDeniedException("Valid " + getUserFriendlyName() + " access token not found. Go to Tools \u279c Settings \u279c Bibliography Manager \u279c Re-Establish Access to acquire a new access token.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected static String syncErrorMessage(Throwable e)
  {
    return "An error occurred while syncing: " + getThrowableMessage(e);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public final void stop()
  {
    if ((serverTask != null) && serverTask.isRunning())
      serverTask.cancel();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Stops the task talking to the server for this library, if there is one, and waits for its thread to end.
   * Closing the database and unlinking the library call this first, because neither may go on while a sync
   * changes entries and the works linked to them.
   */
  public final void stopAndWait()
  {
    if ((serverTask != null) && serverTask.threadIsAlive())
      serverTask.cancelAndWait();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Stops a sync, if one is running, and waits for its thread to end, so that a save does not write the library
   * and the works linked to it while the sync is changing them. A {@link RemoteCheckTask} is left running, since
   * it changes nothing here. A sync runs behind a progress window, so only code that runs while the window is up,
   * such as a shutdown requested from another computer, can start a save during one.
   */
  public final void stopSyncAndWait()
  {
    if ((serverTask instanceof SyncTask) && serverTask.threadIsAlive())
      serverTask.cancelAndWait();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected void updateKey(String oldKey, String newKey)
  {
    if (keyToAllEntry.containsKey(oldKey))
      keyToAllEntry.put(newKey, keyToAllEntry.remove(oldKey));

    if (keyToTrashEntry.containsKey(oldKey))
      keyToTrashEntry.put(newKey, keyToTrashEntry.remove(oldKey));

    if (keyToColl.containsKey(oldKey))
      keyToColl.put(newKey, keyToColl.remove(oldKey));

    nullSwitch(db.getWorkByBibEntryKey(oldKey), work -> work.setBibEntryKey(newKey));

    keyChangeHndlr.accept(oldKey, newKey);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void doMerge(BibEntry_T entry, JsonObj jObj)
  {
    runInFXThread(() ->
    {
      MergeWorksDlgCtrlr mwd;

      try
      {
        mwd = new MergeWorksDlgCtrlr("Merge Remote Changes with Local Changes", Stream.of(entry, BibEntry.create(this, jObj, true)),
                                     entry.getWork(), false, false, Ternary.False, nullSwitch(entry.getWork(), null, HDT_Work::filePath), true);
      }
      catch (IOException e)
      {
        errorPopup("Unable to initialize merge dialog window.");

        // The entry still holds only the local changes, so uploading it would overwrite the
        // remote changes or be rejected as out of date. End the sync instead.

        stop();
        return;
      }

      entry.update(jObj, true, true);

      mwd.showModal();                                          // Just do the merge because the cancel button gets
      entry.writeWithoutISBNOffer(() -> mwd.mergeInto(entry));  // removed from the merge window in this situation

    }, true);

    didMergeDuringSync = true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public BibEntry_T addEntry(EntryType newType)
  {
    BibEntry_T entry = BibEntry.create(this, newType);

    keyToAllEntry.put(entry.getKey(), entry);

    return entry;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void addEntryForUnitTest(BibEntry_T entry)
  {
    assertThatThisIsUnitTestThread();

    keyToAllEntry.put(entry.getKey(), entry);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Reads a library file into this wrapper as {@link #loadAllFromJsonFile} does at load, for a unit test that
   * starts from a file rather than from an empty library.
   */
  public final void loadLibraryFileForTesting(FilePath filePath) throws HyperDataException
  {
    assertThatThisIsUnitTestThread();

    try
    {
      loadAllFromJsonFile(filePath);
    }
    catch (IOException | ParseException e)
    {
      throw new HyperDataException(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Stream<BibEntry_T> getCollectionEntries(String collKey)
  {
    return getNonTrashEntries().filter(item -> item.getCollKeys(false).contains(collKey));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Stream<BibEntry_T> getNonTrashEntries()
  {
    return keyToAllEntry.values().stream().filter(item -> keyToTrashEntry.containsKey(item.getKey()) == false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  Stream<BibEntry_T> getUnsorted()
  {
    Predicate<BibEntry_T> predicate = item ->
      keyToTrashEntry.containsKey(item.getKey()) ?
        false
      :
        item.getCollKeys(true).stream().noneMatch(keyToColl::containsKey);

    return keyToAllEntry.values().stream().filter(predicate);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected void loadFromJSON(JsonObj jObj)
  {
    jObj.getOrAddArray(entryFileNode()).getObjs().forEach(itemJsonObj ->
    {
      BibEntry_T entry = BibEntry.create(this, itemJsonObj, false);

      if (entry == null) return;

      keyToAllEntry.put(entry.getKey(), entry);
    });

    jObj.getArraySafe("trash").getObjs().forEach(itemJsonObj ->
    {
      BibEntry_T entry = BibEntry.create(this, itemJsonObj, false);

      if (entry == null) return;

      keyToAllEntry.put(entry.getKey(), entry);
      keyToTrashEntry.put(entry.getKey(), entry);
    });

    jObj.getArraySafe(collectionFileNode()).getObjs().forEach(collJsonObj ->
    {
      BibCollection_T coll = BibCollection.create(type(), collJsonObj);

      if (coll != null)
        keyToColl.put(coll.getKey(), coll);
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Saves all bibliographic data to persistent storage. Accepts a callback that
   * is invoked the first time the write triggers a retry due to an
   * {@link AccessDeniedException}; the callback receives a status message that the
   * caller can surface in a progress dialog while the rename waits out a cloud-sync
   * conflict. Pass {@code null} if no retry notification is needed.
   * <p>
   * A failure is thrown rather than reported here so that the save this is part of
   * fails as a whole. The records XML files are written after this file, and the
   * integrity manifest written with them would otherwise certify a set of files in
   * which works are linked to entries that were never saved; the next load would
   * then have to unlink those works.
   *
   * @param onRetry callback invoked once when retry begins, or {@code null}
   * @throws HyperDataException if the data could not be assembled or the file could
   *                            not be written; the checksum and preferences recorded
   *                            for the file are left as they were
   */
  public void saveAllToPersistentStorage(Consumer<String> onRetry) throws HyperDataException
  {
    if (db.isOffline()) return;

    StringBuilder json;

    try
    {
      JsonObj jMainObj = new JsonObj();

//---------------------------------------------------------------------------

      {
        JsonArray jArr = new JsonArray();

        getNonTrashEntries().forEach(entry -> entry.saveToJsonArray(jArr));

        jMainObj.put(entryFileNode(), jArr);
      }

//---------------------------------------------------------------------------

      {
        JsonArray jArr = new JsonArray();

        keyToTrashEntry.values().forEach(entry -> entry.saveToJsonArray(jArr));

        jMainObj.put("trash", jArr);
      }

//---------------------------------------------------------------------------

      {
        JsonArray jArr = new JsonArray();

        keyToColl.values().forEach(coll -> coll.saveToJsonArray(jArr));

        jMainObj.put(collectionFileNode(), jArr);
      }

//---------------------------------------------------------------------------

      json = new StringBuilder(jMainObj.toString());
    }
    catch (Throwable e)
    {
      logThrowable(e);
      throw new HyperDataException("An error occurred while saving bibliographic data: " + getThrowableMessage(e), e);
    }

    try
    {
      db.setBibChecksum(db.xmlPath(BIB_FILE_NAME).saveCharSequenceAtomically(json, XML_FILES_CHARSET, onRetry));
      savePrefs();
    }
    catch (IOException e)
    {
      throw new HyperDataException("An error occurred while saving bibliographic data: " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Deprecated
  public final void saveAuthKeysToDBSettings()
  {
    try
    {
      BibAuthKeys.saveToDBSettings(getAuthKeys());
    }
    catch (Exception e)
    {
      errorPopup("An error occurred while saving access token: " + getThrowableMessage(e));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public final void removeSecretsFromKeyring()
  {
    BibAuthKeys.removeFromKeyring(getAuthKeys(), getUserID());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Save secrets to keyring only if it is not empty and they are not saved to the keyring yet
   * @return False if it is non-empty and saving wasn't successful; true otherwise
   */
  public boolean saveSecretsToKeyringIfUnsaved()
  {
    return BibAuthKeys.saveToKeyringIfUnsaved(getAuthKeys(), getUserID());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Determines whether the authKeys can immediately be saved to the keyring but haven't been yet
   * @return True if userID is not null or blank, authKeys are not null or blank, but they have
   * not been saved to the keyring yet. False otherwise.
   */
  public boolean secretsStillNeedToBeSavedToKeyring()
  {
    return strNotNullOrBlank(getUserID()) && BibAuthKeys.stillNeedsToBeSavedToKeyring(getAuthKeys());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public int numericID(String key)
  {
    int ndx = keyList.indexOf(key);

    if (ndx < 0)
    {
      ndx = keyList.size();
      keyList.add(key);
    }

    return ndx + 1;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

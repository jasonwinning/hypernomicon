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

package org.hypernomicon.bib.zotero;

import static org.hypernomicon.App.debugLog;
import static org.hypernomicon.bib.data.EntryType.*;
import static org.hypernomicon.bib.zotero.ZoteroWrapper.ZoteroHeader.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.util.http.HttpStatusCode.*;
import static org.hypernomicon.util.MediaUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.util.json.JsonObj.*;

import java.io.*;
import java.net.SocketException;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.security.*;
import java.time.Instant;
import java.util.*;
import java.util.function.Consumer;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import java.net.http.HttpHeaders;
import java.net.http.HttpRequest;
import java.net.http.HttpRequest.BodyPublishers;

import org.json.simple.parser.ParseException;
import org.jspecify.annotations.NonNull;

import com.google.common.collect.EnumHashBiMap;
import com.google.common.collect.Lists;

import javafx.concurrent.Worker.State;

import org.hypernomicon.Const.PrefKey;
import org.hypernomicon.HyperTask;
import org.hypernomicon.bib.auth.BibAuthKeys;
import org.hypernomicon.bib.LibraryWrapper;
import org.hypernomicon.bib.data.EntryType;
import org.hypernomicon.bib.zotero.auth.ZoteroAuthKeys;
import org.hypernomicon.model.Exceptions.*;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.http.*;
import org.hypernomicon.util.http.AsyncHttpClient.HttpRequestType;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

//---------------------------------------------------------------------------

public final class ZoteroWrapper extends LibraryWrapper<ZoteroItem, ZoteroCollection>
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final String userID;
  private String userName = "";
  private ZoteroAuthKeys authKeys;
  private long offlineLibVersion = -1, onlineLibVersion = -1;
  private Instant backoffTime = null, retryTime = null;

  private static final EnumHashBiMap<EntryType, String> entryTypeMap = initTypeMap();

  private static volatile EnumMap<EntryType, JsonObj> templates = null;

  private enum ZoteroCmd
  {
    readItems , readTrash    , readTrashVersions, readChangedItemVersions, readProfile,
    writeItems, readDeletions, readCollections  , readChangedCollVersions
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private ZoteroWrapper(ZoteroAuthKeys authKeys, String userID, String userName) throws HyperDataException
  {
    this.userID = userID;

    if (strNotNullOrBlank(userID) && BibAuthKeys.isEmpty(authKeys))
      authKeys = ZoteroAuthKeys.loadFromKeyring(userID);

    enableSyncOnThisComputer(authKeys, userID, userName, false);
  }

//---------------------------------------------------------------------------

  static JsonObj getTemplate(EntryType type)   { return templates.get(type); }

  @Override public LibraryType type()          { return LibraryType.ltZotero; }
  @Override public String entryFileNode()      { return "items"; }
  @Override public String collectionFileNode() { return "collections"; }
  @Override public String getUserName()        { return userName; }
  @Override public String getUserID()          { return userID; }

  @Override public EnumHashBiMap<EntryType, String> getEntryTypeMap() { return entryTypeMap; }

  @Override protected ZoteroAuthKeys getAuthKeys() { return authKeys; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @NonNull
  public static ZoteroWrapper create(ZoteroAuthKeys authKeys, String userID, String userName, FilePath filePath) throws IOException, ParseException, HyperDataException
  {
    ZoteroWrapper wrapper = new ZoteroWrapper(authKeys, userID, userName);

    wrapper.loadAllFromJsonFile(filePath);

    return wrapper;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static ZoteroWrapper createForTesting() throws HyperDataException
  {
    assertThatThisIsUnitTestThread();
    return new ZoteroWrapper(null, "", "");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Initializes the item templates the way loading a library file does (see
   * {@link #loadAllFromJsonFile}), so that a wrapper from {@link #createForTesting()} can create
   * entries offline. Kept out of createForTesting itself because
   * {@link #retrieveMetadataAndSaveToFile} has to run while the bundled template file is out of
   * date, which is exactly when initializing from it would fail.
   */
  public static void initTemplatesForTesting() throws HyperDataException
  {
    assertThatThisIsUnitTestThread();

    try
    {
      initTemplates();
    }
    catch (IOException | ParseException e)
    {
      throw new HyperDataException(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static JsonObj getTemplateInitIfNecessary(EntryType type) throws IOException, ParseException, HDB_InternalError
  {
    initTemplates();

    return templates.get(type).deepCopy();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private JsonArray doWriteCommand(ZoteroCmd command, String jsonPostData) throws CancelledTaskException, UnsupportedOperationException, IOException, ParseException
  {
    String url = "https://api.zotero.org/users/" + userID + '/';

    switch (command)
    {
      case writeItems:
        url += "items";
        break;

      default:
        return null;
    }

    JsonArray jsonArray = doHttpRequest(url, HttpRequestType.post, jsonPostData);

    return switch (jsonClient.getStatusCode())
    {
      case SC_OK,
           SC_NOT_MODIFIED,
           SC_PRECONDITION_FAILED

        -> jsonArray;

      case SC_UNAUTHORIZED,
           SC_FORBIDDEN

        -> throw newAccessDeniedException();

      default

        -> throw new HttpResponseException(jsonClient.getStatusCode(), jsonClient.getLastUrl());
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private JsonArray doReadCommand(ZoteroCmd command, String itemKey, String collectionKey) throws CancelledTaskException, UnsupportedOperationException, IOException, ParseException
  {
    String url = "https://api.zotero.org/users/" + userID + '/';

    switch (command)
    {
      case readProfile:
        url += "keys/current";
        break;

      case readCollections:
        if (strNotNullOrBlank(collectionKey))
          url += "collections?collectionKey=" + collectionKey;
        else
          url += "collections";
        break;

      case readItems:
        if (strNotNullOrBlank(itemKey))
          url += "items?itemKey=" + itemKey;
        else
          url += "items";
        break;

      case readDeletions:
        url += "deleted?since=" + offlineLibVersion;
        break;

      case readChangedItemVersions:
        url += "items?since=" + offlineLibVersion + "&format=versions";
        break;

      case readChangedCollVersions:
        url += "collections?since=" + offlineLibVersion + "&format=versions";
        break;

      case readTrashVersions:
        url += "items/trash?format=versions";
        break;

      case readTrash:
        if (strNotNullOrBlank(itemKey))
          url += "items/trash?itemKey=" + itemKey;
        else
          url += "items/trash";
        break;

      default:
        return null;
    }

    JsonArray jsonArray = doHttpRequest(url, HttpRequestType.get, null);

    return switch (jsonClient.getStatusCode())
    {
      case SC_OK,
           SC_NOT_MODIFIED,
           SC_PRECONDITION_FAILED

        -> jsonArray;

      case SC_UNAUTHORIZED,
           SC_FORBIDDEN

        -> throw newAccessDeniedException();

      default

        -> throw new HttpResponseException(jsonClient.getStatusCode(), jsonClient.getLastUrl());
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public enum ZoteroHeader
  {
    Zotero_API_Version("Zotero-API-Version"),
    Zotero_API_Key("Zotero-API-Key"),
    Zotero_Write_Token("Zotero-Write-Token"),
    If_Unmodified_Since_Version("If-Unmodified-Since-Version"),
    Last_Modified_Version("Last-Modified-Version"),
    Backoff("Backoff"),
    Retry_After("Retry-After");

    private final String name;

    ZoteroHeader(String name) { this.name = name; }

    @Override public String toString() { return name; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void waitUntilItIs(Instant time) throws CancelledTaskException
  {
    if (time == null) return;

    while (time.isAfter(Instant.now()))
    {
      sleepForMillis(30);
      HyperTask.throwExceptionIfCancelled(serverTask);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private JsonArray doHttpRequest(String url, HttpRequestType requestType, String postJsonData) throws IOException, UnsupportedOperationException, ParseException, CancelledTaskException
  {
    waitUntilItIs(retryTime);
    waitUntilItIs(backoffTime);

    HttpRequest.Builder rb = AsyncHttpClient.requestBuilder(url)
      .header(HttpHeader.Content_Type.toString(), "application/json")
      .header(Zotero_API_Version.toString(), "3")
      .header(If_Unmodified_Since_Version.toString(), String.valueOf(offlineLibVersion));

    if (BibAuthKeys.isNotEmpty(authKeys))
      rb = rb.header(Zotero_API_Key.toString(), ZoteroAuthKeys.getApiKey(authKeys));

    HttpRequest httpRequest = switch (requestType)
    {
      case post -> rb.header(Zotero_Write_Token.toString(), generateWriteToken())
                     .POST(BodyPublishers.ofString(postJsonData, StandardCharsets.UTF_8)).build();

      case get  -> rb.GET().build();

      default   -> throw new UnsupportedOperationException(requestType.name());
    };

    JsonArray jsonArray;

    try
    {
      jsonArray = jsonClient.requestArrayInThisThread(httpRequest);
    }
    catch (SocketException e)
    {
      HyperTask.throwExceptionIfCancelled(serverTask);
      throw e;
    }

    HttpHeaders headers = jsonClient.getHeaders();

    if (headers != null)
    {
      headers.firstValue(Last_Modified_Version.toString()).ifPresent(val ->
        onlineLibVersion = parseInt(val, -1));

      headers.firstValue(Backoff.toString()).ifPresent(val ->
      {
        int sec = parseInt(val, -1);
        if (sec > 0)
          backoffTime = Instant.now().plusMillis(sec * 1000L);
      });

      headers.firstValue(Retry_After.toString()).ifPresent(val ->
      {
        int sec = parseInt(val, -1);
        if (sec > 0)
          retryTime = Instant.now().plusMillis(sec * 1000L);
      });
    }

    HyperTask.throwExceptionIfCancelled(serverTask);

    return jsonArray;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Generates a random hexadecimal string of 32 characters
   * <br>Example: 981579dd7bbb22edbcd44a8b21458bd3
   * @return the generated string
   */
  private static String generateWriteToken()
  {
    return randomHexStr(32);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  JsonObj getCreatorTypes() throws UnsupportedOperationException, IOException, ParseException, CancelledTaskException
  {
    JsonObj jObj = new JsonObj();

    for (String zType : streamToIterable(entryTypeMap.values().stream().sorted()))
    {
      jObj.put(zType, doHttpRequest("https://api.zotero.org/itemTypeCreatorTypes?itemType=" + zType, HttpRequestType.get, null));
    }

    return jObj;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  JsonArray getTemplates(boolean getItemTypesFromServer) throws UnsupportedOperationException, IOException, ParseException, CancelledTaskException
  {
    Stream<String> typesStream;

    if (getItemTypesFromServer)
    {
      JsonArray jTypesArr = doHttpRequest("https://api.zotero.org/itemTypes", HttpRequestType.get, null);
      typesStream = jTypesArr.objStream().map(jObj -> jObj.getStr("itemType")).filter(zType -> ZoteroItem.nonItemTypes.contains(zType) == false);
    }
    else
      typesStream = entryTypeMap.values().stream();

    JsonArray jTemplatesArr = new JsonArray();

    for (String zType : streamToIterable(typesStream.sorted()))
    {
      JsonObj jTemplateObj = doHttpRequest("https://api.zotero.org/items/new?itemType=" + zType, HttpRequestType.get, null).getObj(0);

      // The itemType spelling inside the response body has drifted over time (webpage vs.
      // webPage, preprint vs. Preprint) and can disagree with the /itemTypes enumeration
      // the request was built from; the requested name is the canonical one, so make the
      // template consistent with it.

      jTemplateObj.put("itemType", zType);

      jTemplatesArr.add(jTemplateObj);
    }

    return jTemplatesArr;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void retrieveMetadataAndSaveToFile(boolean getCreatorsNotTemplates)
  {
    try
    {
      ZoteroWrapper zoteroWrapper = createForTesting();

      StringBuilder json;

      if (getCreatorsNotTemplates)
        json = new StringBuilder(zoteroWrapper.getCreatorTypes().toString());
      else
      {
        JsonArray jTemplatesArr = zoteroWrapper.getTemplates(true);

        // Refuse to save a template file that initTemplates would reject at every
        // subsequent startup (HDB_InternalError 77654). An unmapped item type here
        // means Zotero added or renamed an item type; the correct response is a
        // deliberate entryTypeMap update, not a file refresh.

        for (JsonObj jTemplateObj : jTemplatesArr.getObjs())
        {
          String itemTypeStr = jTemplateObj.getStrSafe("itemType");

          if (entryTypeMap.inverse().containsKey(itemTypeStr) == false)
            throw new HyperDataException("Not saving template file: item type \"" + itemTypeStr + "\" is not present in the entry type map.");
        }

        json = new StringBuilder(jTemplatesArr.toString());
      }

      FilePath filePath = db.xmlPath(getCreatorsNotTemplates ?
        ZOTERO_CREATOR_TYPES_FILE_NAME
      :
        ZOTERO_TEMPLATE_FILE_NAME);

      filePath.saveCharSequenceAtomically(json, XML_FILES_CHARSET);
    }
    catch (UnsupportedOperationException | IOException | ParseException | CancelledTaskException | HyperDataException e)
    {
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public SyncTask createNewSyncTask(String message) throws HyperDataException
  {
    prepareAuthKeys();

    return createNewSyncTaskInt(message);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void prepareAuthKeys() throws HyperDataException
  {
    if (strNotNullOrBlank(userID) && BibAuthKeys.isEmpty(authKeys))
    {
      authKeys = ZoteroAuthKeys.loadFromKeyring(userID);

      enableSyncOnThisComputer(authKeys, userID, userName, false);
    }
    else
      BibAuthKeys.saveToKeyringIfUnsaved(authKeys, userID);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Makes the request a sync starts with when nothing was changed here: the library version in the response
   * says whether anything changed on the server since the version this library was last brought up to.
   */
  @Override public RemoteCheckTask createRemoteCheckTask() throws HyperDataException
  {
    prepareAuthKeys();

    return setServerTask(new RemoteCheckTask(keyToAllEntry.values()) { @Override protected void checkServer() throws CancelledTaskException, HyperDataException
    {
      try
      {
        doReadCommand(ZoteroCmd.readChangedCollVersions, "", "");
      }
      catch (UnsupportedOperationException | IOException | ParseException e)
      {
        throw new HyperDataException(syncErrorMessage(e), e);
      }

      // After any other response the sync ends without changing anything; see its first call to getRemoteUpdates

      int statusCode = jsonClient.getStatusCode();

      if (((statusCode == SC_OK) || (statusCode == SC_NOT_MODIFIED)) && (onlineLibVersion > offlineLibVersion))
        setRemoteChangesFound();
    }});
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private SyncTask createNewSyncTaskInt(String message) { return setServerTask(new SyncTask(message)
  {
    @Override public void call() throws CancelledTaskException, HyperDataException
    {

    //---------------------------------------------------------------------------
    // The algorithm for Zotero syncing is described here:
    // https://www.zotero.org/support/dev/web_api/v3/syncing

      didMergeDuringSync = false;

      try
      {

    /* ******************************************* */
    /*        Try sending local updates            */
    /* ******************************************* */

        int statusCode;

        if (syncChangedEntriesToServer() == false)
          statusCode = SC_PRECONDITION_FAILED;
        else
          statusCode = jsonClient.getStatusCode();

    /* ******************************************* */
    /*         Retrieve remote updates             */
    /* ******************************************* */

        while (statusCode == SC_PRECONDITION_FAILED)
        {
          if (false == getRemoteUpdates(ZoteroCmd.readChangedCollVersions, ZoteroCmd.readCollections, keyToColl)) return;

          if (onlineLibVersion <= offlineLibVersion)
            return;

          changed = true;

          if (false == getRemoteUpdates(ZoteroCmd.readChangedItemVersions, ZoteroCmd.readItems, keyToAllEntry  )) return;
          if (false == getRemoteUpdates(ZoteroCmd.readTrashVersions,       ZoteroCmd.readTrash, keyToTrashEntry)) return;

      /* ******************************************* */
      /*       Retrieve remote deletions             */
      /* ******************************************* */

          JsonArray jArr = doReadCommand(ZoteroCmd.readDeletions, "", "");

          if (jsonClient.getStatusCode() != SC_OK) return;

          jArr.getObj(0).getArraySafe("items").strStream().forEach(key ->
          {
            if (keyToAllEntry.containsKey(key))
            {
              // A remote deletion will simply override local changes. Undocument code to change this behavior.

//              ZoteroItem item = keyToAllEntry.get(key);
//
//              if (item.isSynced())
//              {
                HDT_Work work = db.getWorkByBibEntryKey(key);
                if (work != null)
                  work.setBibEntryKey("");

                keyToAllEntry.remove(key);
                keyToTrashEntry.remove(key);
//              }
//              else
//              {
//                // Perform conflict resolution!
//                noOp();
//              }
            }
          });

          jArr.getObj(0).getArraySafe("collections").strStream().forEach(key ->
          {
            if (keyToColl.containsKey(key))
            {
              // A remote deletion will simply override local changes. Undocument code to change this behavior.

//              ZoteroCollection coll = keyToColl.get(key);
//
//              if (coll.isSynced())
//              {
                keyToColl.remove(key);
//              }
//              else
//              {
//                // Perform conflict resolution!
//                noOp();
//              }
            }
          });

          if (jsonClient.getStatusCode() == SC_OK)
            offlineLibVersion = onlineLibVersion;
          else
            return;

      /* ******************************************* */
      /*      Try sending local updates again        */
      /* ******************************************* */

          syncChangedEntriesToServer();

          statusCode = jsonClient.getStatusCode();
        }

        offlineLibVersion = onlineLibVersion;

        debugLog("libraryVersion: " + offlineLibVersion);
      }
      catch (UnsupportedOperationException | IOException | ParseException e)
      {
        throw new HyperDataException(syncErrorMessage(e), e);
      }
    }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    private boolean syncChangedEntriesToServer() throws CancelledTaskException, UnsupportedOperationException, IOException, ParseException
    {
      // uploadQueue is implemented as an array because indices are returned by server
      List<ZoteroItem> uploadQueue = getAllEntries().stream().filter(Predicate.not(ZoteroItem::isSynced)).collect(Collectors.toCollection(ArrayList::new));

      if (uploadQueue.isEmpty()) return false;

      int statusCode = SC_OK;
      JsonArray jArr = new JsonArray();

      while ((uploadQueue.size() > 0) && (statusCode == SC_OK) && ((serverTask == null) || (serverTask.isCancelled() == false)))
      {
        jArr.clear();

        int uploadCount = Math.min(uploadQueue.size(), 50);
        for (int ndx = 0; ndx < uploadCount; ndx++)
          jArr.add(uploadQueue.get(ndx).exportStandaloneJsonObj(true));

        jArr = doWriteCommand(ZoteroCmd.writeItems, jArr.toString());

        statusCode = jsonClient.getStatusCode();

        if (statusCode == SC_OK)
        {
          // Set for each batch rather than once the push returns, so that the server keys applied
          // from this batch are saved even if a later batch's request throws

          changed = true;

          JsonObj jSuccess   = jArr.getObj(0).getObj("successful"),
                  jUnchanged = jArr.getObj(0).getObj("unchanged"),
                  jFailed    = jArr.getObj(0).getObj("failed");

          if ((jUnchanged.keySet().isEmpty() == false) || (jFailed.keySet().isEmpty() == false))
            showWriteErrorMessages(jUnchanged, jFailed, uploadQueue);

          jSuccess.keySet().forEach(queueNdx ->
          {
            JsonObj jObj = jSuccess.getObj(queueNdx);
            ZoteroItem item = uploadQueue.get(parseInt(queueNdx, -1)); // here we take advantage of the fact that the upload "queue" is an array

            String oldKey = item.getKey();
            boolean newEntry = item.isNewEntry();

            item.update(jObj, false, false);

            if (newEntry)
              updateKey(oldKey, item.getKey());

            keyToAllEntry.putIfAbsent(item.getKey(), item);

            if (item.getVersion() > onlineLibVersion)
              onlineLibVersion = item.getVersion();
          });

          jUnchanged.keySet().forEach(queueNdx -> getEntryByKey(jUnchanged.getStr(queueNdx)).mergeWithBackupCopy());

          // A 200 means the library had not changed since the version this request was sent with, so this batch's
          // writes are the only changes since then. Zotero's sync protocol has the next write sent with the version
          // they produced; sent with the old one, the next batch would be refused with a 412.

          offlineLibVersion = onlineLibVersion;

          uploadQueue.subList(0, uploadCount).clear();
        }
      }

      return true;
    }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    @SuppressWarnings("unchecked")
    private <ZEntity extends ZoteroEntity> boolean getRemoteUpdates(ZoteroCmd versionsCmd, ZoteroCmd readCmd, Map<String, ZEntity> keyToEntity)
        throws CancelledTaskException, UnsupportedOperationException, IOException, ParseException
    {
      JsonArray jArr = doReadCommand(versionsCmd, "", "");

      if ((jsonClient.getStatusCode() == SC_OK) || (jsonClient.getStatusCode() == SC_NOT_MODIFIED))
        if (onlineLibVersion <= offlineLibVersion)
          return true;

      List<String> downloadQueue = new ArrayList<>();

      if (jsonClient.getStatusCode() == SC_OK)
      {
        JsonObj jObj = jArr.getObj(0);

        if (versionsCmd == ZoteroCmd.readTrashVersions)
        {
          // An item in the local trash that is not in the remote trash was remotely restored. An item in the remote
          // trash that is outside the local trash was remotely trashed, so its object moves into the local trash,
          // where it is updated below instead of being read in again as a second object with the same key.

          keyToTrashEntry.entrySet().removeIf(entry -> jObj.containsKey(entry.getKey()) == false);
          jObj.keySet().forEach(key -> nullSwitch(keyToAllEntry.get(key), item -> keyToTrashEntry.putIfAbsent(key, item)));
        }

        jObj.keySet().forEach(key ->
        {
          ZEntity entity = keyToEntity.get(key);

          if (entity == null)
            downloadQueue.add(key);
          else
          {
            long onlineVersion = jObj.getLong(key, -1);
            if (entity.getVersion() < onlineVersion)
              downloadQueue.add(key);
          }
        });
      }

      while ((downloadQueue.size() > 0) && (jsonClient.getStatusCode() == SC_OK))
      {
        String keys = String.join(",", downloadQueue.subList(0, Math.min(downloadQueue.size(), 50)));

        jArr = readCmd == ZoteroCmd.readCollections ?
          doReadCommand(ZoteroCmd.readCollections, "", keys)
        :
          doReadCommand(readCmd, keys, "");

        if (jsonClient.getStatusCode() == SC_OK)
        {
          jArr.getObjs().forEach(jObj ->
          {
            String key = jObj.getStrSafe("key");
            ZEntity entity = keyToEntity.get(key);

            if (entity == null)
            {
              entity = (ZEntity)(readCmd == ZoteroCmd.readCollections ?
                new ZoteroCollection(jObj)
              :
                ZoteroItem.create(ZoteroWrapper.this, jObj));

              if (entity != null)
              {
                keyToEntity.put(key, entity);

                if (readCmd == ZoteroCmd.readTrash)  // As when the library file is loaded, an item in the trash is also among all entries
                  keyToAllEntry.put(key, (ZoteroItem)entity);
              }
            }
            else
            {
              boolean okToMerge = true;

              if (readCmd != ZoteroCmd.readCollections)
              {
                ZoteroItem zItem = (ZoteroItem)entity;
                String entryTypeStr = ZoteroItem.getEntryTypeStrFromSpecifiedJson(jObj.getObj("data"));

                if (parseEntryType(entryTypeStr) == etOther)
                {
                  okToMerge = false;

                  if (zItem.linkedToWork())
                  {
                    int workID = zItem.getWork().getID();
                    zItem.unassignWork();
                    warningPopup("Unassigning work record due to unrecognized entry type: \"" + entryTypeStr + "\"\n\nWork ID: " + workID);
                  }
                }
              }

              if (entity.isSynced())
              {
                long onlineVersion = jObj.getLong("version", -1);
                if (entity.getVersion() < onlineVersion)
                  entity.update(jObj, true, false);
              }
              else
              {
                if (okToMerge && (readCmd != ZoteroCmd.readCollections))
                  doMerge((ZoteroItem)entity, jObj);
                else
                  entity.update(jObj, true, false);     // Conflict resolution is only implemented for items, not collections
              }
            }

            downloadQueue.remove(key);
          });
        }
      }

      return (jsonClient.getStatusCode() == SC_OK) || (jsonClient.getStatusCode() == SC_NOT_MODIFIED);
    }

  }); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void showWriteErrorMessages(JsonObj jUnchanged, JsonObj jFailed, List<ZoteroItem> uploadQueue)
  {
    List<String> errMsgList = Lists.newArrayList("Attempt(s) to upload changes to server failed:");

    String unchanged = jUnchanged.keySet().stream().map(jUnchanged::getStr).collect(Collectors.joining(", "));

    if (strNotNullOrBlank(unchanged))
      errMsgList.add("Unchanged: " + unchanged);

    jFailed.keySet().forEach(queueNdx ->
    {
      ZoteroItem item = uploadQueue.get(parseInt(queueNdx, -1));
      JsonObj jError = jFailed.getObj(queueNdx);
      errMsgList.add(item.getKey() + " code: " + jError.getLong("code", -1) + ' ' + jError.getStr("message"));
    });

    errorPopup(strListToStr(errMsgList, false));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void getProfileInfoFromServer(Consumer<String> successHndlr, Consumer<Throwable> failHndlr)
  {

//---------------------------------------------------------------------------

    HyperTask hyperTask = new HyperTask("GetZoteroProfileInfo", false)
    {
      @Override protected void call() throws HyperDataException, CancelledTaskException
      {
        try
        {
          JsonObj profile = doReadCommand(ZoteroCmd.readProfile, "", "").getObj(0);

          userName = profile.getStrSafe("username");
        }
        catch (UnsupportedOperationException | IOException | ParseException e)
        {
          throw new HyperDataException("An error occurred while retrieving profile information from server: " + getThrowableMessage(e), e);
        }
      }

    }.setSilent(true);

//---------------------------------------------------------------------------

    hyperTask.addDoneHandler(state ->
    {
      if ((state == State.FAILED) || (state == State.CANCELLED))
        failHndlr.accept(hyperTask.getException());
      else
        successHndlr.accept(userName);
    });

    hyperTask.startWithNewThread(true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void enableSyncOnThisComputer(BibAuthKeys authKeys, String userID, String userName, boolean reestablishing) throws HyperDataException
  {
    if (this.userID.equals(userID) == false)
    {
      // This can only happen when reestablishing or there is data corruption.
      throw new HyperDataException("User ID for local entries is " + this.userID + ", but user ID from server is " + userID);
    }

    this.authKeys = (ZoteroAuthKeys) authKeys;
    this.userName = userName;

    BibAuthKeys.saveToKeyringIfUnsaved(this.authKeys, this.userID);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void savePrefs()
  {
    db.prefs.putLong(PrefKey.BIB_LIBRARY_VERSION, offlineLibVersion);

    db.prefs.put(PrefKey.BIB_USER_ID, userID);
    db.prefs.put(PrefKey.BIB_USER_NAME, userName);
    db.prefs.put(PrefKey.BIB_LIBRARY_TYPE, type().descriptor);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected void loadAllFromJsonFile(FilePath filePath) throws IOException, ParseException, HDB_InternalError
  {
    JsonObj jMainObj = null;
    MessageDigest md = newMessageDigest();

    try (InputStream in = Files.newInputStream(filePath.toPath());
         DigestInputStream dis = new DigestInputStream(in, md))
    {
      jMainObj = parseJsonObj(new InputStreamReader(dis, XML_FILES_CHARSET));
    }
    catch (FileNotFoundException | NoSuchFileException e)
    {
      noOp();  // This happens when first linking to Zotero
    }

    if (jMainObj != null)
    {
      db.setBibChecksum(digestHexStr(md));
      offlineLibVersion = db.prefs.getLong(PrefKey.BIB_LIBRARY_VERSION, -1);

      loadFromJSON(jMainObj);
    }

    initTemplates();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static synchronized void initTemplates() throws IOException, ParseException, HDB_InternalError
  {
    if (templates != null) return;

    templates = new EnumMap<>(EntryType.class);

    StringBuilder sb = new StringBuilder();

    readResourceTextFile("resources/" + ZOTERO_TEMPLATE_FILE_NAME, sb);
    JsonArray jArr = parseJson(sb.toString());

    if (jArr == null)
      throw new HDB_InternalError(77653);

    for (JsonObj jObj : jArr.getObjs())
    {
      EntryType entryType = entryTypeMap.inverse().getOrDefault(jObj.getStrSafe("itemType"), etOther);

      if (entryType == etOther)
        throw new HDB_InternalError(77654);

      templates.put(entryType, jObj);
    }

    // Make sure the set of item types in the templates is the same as the ones in the type map

    if ((entryTypeMap.size() != templates.size()) ||
        (entryTypeMap.keySet().containsAll(templates.keySet()) == false))
    {
      throw new HDB_InternalError(77655);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static EnumHashBiMap<EntryType, String> initTypeMap()
  {
    EnumHashBiMap<EntryType, String> map = EnumHashBiMap.create(EntryType.class);

    map.put(etArtwork, "artwork");
    map.put(etAudioRecording, "audioRecording");
    map.put(etBill, "bill");
    map.put(etBlogPost, "blogPost");
    map.put(etBook, "book");
    map.put(etBookChapter, "bookSection");
    map.put(etCase, "case");
    map.put(etConferencePaper, "conferencePaper");
    map.put(etDataSet, "dataset");
    map.put(etDictionaryEntry, "dictionaryEntry");
    map.put(etDocument, "document");
    map.put(etEmail, "email");
    map.put(etEncyclopediaArticle, "encyclopediaArticle");
    map.put(etFilm, "film");
    map.put(etForumPost, "forumPost");
    map.put(etHearing, "hearing");
    map.put(etInstantMessage, "instantMessage");
    map.put(etInterview, "interview");
    map.put(etJournalArticle, "journalArticle");
    map.put(etLetter, "letter");
    map.put(etMagazineArticle, "magazineArticle");
    map.put(etManuscript, "manuscript");
    map.put(etMap, "map");
    map.put(etNewspaperArticle, "newspaperArticle");
    map.put(etPatent, "patent");
    map.put(etPodcast, "podcast");
    map.put(etPreprint, "preprint");
    map.put(etPresentation, "presentation");
    map.put(etRadioBroadcast, "radioBroadcast");
    map.put(etReport, "report");
    map.put(etSoftware, "computerProgram");
    map.put(etStandard, "standard");
    map.put(etStatute, "statute");
    map.put(etTVBroadcast, "tvBroadcast");
    map.put(etThesis, "thesis");
    map.put(etVideoRecording, "videoRecording");
    map.put(etWebPage, "webpage");

    return map;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

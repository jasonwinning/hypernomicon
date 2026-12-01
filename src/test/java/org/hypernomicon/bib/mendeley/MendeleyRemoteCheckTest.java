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

package org.hypernomicon.bib.mendeley;

import static org.hypernomicon.util.Util.*;

import static org.junit.jupiter.api.Assertions.*;

import java.lang.reflect.Proxy;
import java.util.*;

import org.hypernomicon.bib.BibEntity;
import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.bib.LibraryWrapper.RemoteCheckTask;
import org.hypernomicon.bib.data.EntryType;
import org.hypernomicon.bib.mendeley.MendeleyWrapper.LocalState;
import org.hypernomicon.bib.mendeley.MendeleyWrapper.ReadResponse;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

import org.json.simple.parser.ParseException;
import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * A sync with nothing to do runs without a progress window when the check for remote changes finds none, so the
 * check must find every change the sync would make: a "no" from it skips the sync. These tests hold the check's
 * rules for each read to the sync's own: a document read again only because the read starts a little before the
 * last sync is no change, and everything else the sync would add, change, delete or move into or out of the
 * trash is one. A read with more pages counts as a change without the rest being read. They also cover the
 * check's first step, its scan for changes made here, which makes asking the server unnecessary.
 */
class MendeleyRemoteCheckTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String TIME = "2026-11-01T10:00:00Z", LATER = "2026-11-01T10:00:03Z";

  private static final LocalState LOCAL_STATE = new LocalState(Map.of("doc", parseIso8601(TIME), "trashedDoc", parseIso8601(TIME)),
                                                               Set.of("trashedDoc"),
                                                               Map.of("folder", parseIso8601(TIME)));

//---------------------------------------------------------------------------

  private static ReadResponse page(String json) throws ParseException
  {
    return new ReadResponse(JsonObj.parseJson(json), null, false);
  }

  private static ReadResponse pageWithMore(String json) throws ParseException
  {
    return new ReadResponse(JsonObj.parseJson(json), null, true);
  }

  private static String document(String id, String lastModified)
  {
    return "{\"id\":\"" + id + "\",\"last_modified\":\"" + lastModified + "\"}";
  }

  private static JsonArray folders(String... ids) throws ParseException
  {
    StringBuilder json = new StringBuilder("[");

    for (String id : ids)
      json.append(json.length() > 1 ? "," : "").append("{\"id\":\"").append(id).append("\",\"modified\":\"").append(TIME).append("\"}");

    return JsonObj.parseJson(json.append(']').toString());
  }

//---------------------------------------------------------------------------

  @Test
  void deletionsChangeOnlyEntriesThatAreHere() throws ParseException
  {
    assertFalse(MendeleyWrapper.deletionsShowChange(page("[]"), LOCAL_STATE), "Nothing deleted is no change");
    assertFalse(MendeleyWrapper.deletionsShowChange(page("[{\"id\":\"elsewhere\"}]"), LOCAL_STATE), "A deletion of an entry that is not here is no change");
    assertTrue (MendeleyWrapper.deletionsShowChange(page("[{\"id\":\"doc\"}]"), LOCAL_STATE), "A deletion of an entry that is here is a change");
    assertTrue (MendeleyWrapper.deletionsShowChange(pageWithMore("[]"), LOCAL_STATE), "More pages count as a change");
  }

//---------------------------------------------------------------------------

  @Test
  void documentsReadAgainUnchangedAreNoChange() throws ParseException
  {
    assertFalse(MendeleyWrapper.documentsShowChange(page("[]"), LOCAL_STATE), "Nothing changed is no change");
    assertFalse(MendeleyWrapper.documentsShowChange(page('[' + document("doc", TIME) + ']'), LOCAL_STATE), "A document read again unchanged is no change");

    assertTrue(MendeleyWrapper.documentsShowChange(page('[' + document("doc"       , LATER) + ']'), LOCAL_STATE), "A document changed on the server is a change");
    assertTrue(MendeleyWrapper.documentsShowChange(page('[' + document("newDoc"    , TIME ) + ']'), LOCAL_STATE), "A document new here is a change");
    assertTrue(MendeleyWrapper.documentsShowChange(page('[' + document("trashedDoc", TIME ) + ']'), LOCAL_STATE), "A document out of the trash there but in it here is a change");
    assertTrue(MendeleyWrapper.documentsShowChange(pageWithMore('[' + document("doc", TIME) + ']'), LOCAL_STATE), "More pages count as a change");
  }

//---------------------------------------------------------------------------

  @Test
  void trashedDocumentsAlreadyInTheTrashHereAreNoChange() throws ParseException
  {
    assertFalse(MendeleyWrapper.trashShowsChange(page("[]"), LOCAL_STATE), "Nothing trashed is no change");
    assertFalse(MendeleyWrapper.trashShowsChange(page('[' + document("trashedDoc", TIME) + ']'), LOCAL_STATE), "A document already in the trash here, unchanged, is no change");

    assertTrue(MendeleyWrapper.trashShowsChange(page('[' + document("trashedDoc", LATER) + ']'), LOCAL_STATE), "A trashed document changed on the server is a change");
    assertTrue(MendeleyWrapper.trashShowsChange(page('[' + document("doc"       , TIME ) + ']'), LOCAL_STATE), "A document in the trash there but not here is a change");
    assertTrue(MendeleyWrapper.trashShowsChange(page('[' + document("newDoc"    , TIME ) + ']'), LOCAL_STATE), "A trashed document new here is a change");
    assertTrue(MendeleyWrapper.trashShowsChange(pageWithMore("[]"), LOCAL_STATE), "More pages count as a change");
  }

//---------------------------------------------------------------------------

  @Test
  void foldersChangeWhenAddedChangedOrRemoved() throws ParseException
  {
    assertFalse(MendeleyWrapper.foldersShowChange(folders("folder"), LOCAL_STATE), "The same folders, unchanged, are no change");

    assertTrue(MendeleyWrapper.foldersShowChange(folders("folder", "newFolder"), LOCAL_STATE), "A folder new here is a change");
    assertTrue(MendeleyWrapper.foldersShowChange(folders(), LOCAL_STATE), "A folder the server no longer has is a change");

    JsonArray changedFolder = JsonObj.parseJson("[{\"id\":\"folder\",\"modified\":\"" + LATER + "\"}]");
    assertTrue(MendeleyWrapper.foldersShowChange(changedFolder, LOCAL_STATE), "A folder changed on the server is a change");

    LocalState noFolders = new LocalState(Map.of(), Set.of(), Map.of());
    assertFalse(MendeleyWrapper.foldersShowChange(folders(), noFolders), "No folders on either side is no change");
  }

//---------------------------------------------------------------------------

  /**
   * A check whose server step only records that it was reached, so that the check's scan for changes made here
   * can run on the test's thread.
   */
  private static final class ScanOnlyCheck extends RemoteCheckTask
  {
    private boolean serverAsked = false;

    private ScanOnlyCheck(Collection<? extends BibEntity> entries) { super(entries); }

    @Override protected void checkServer() { serverAsked = true; }

    private boolean runHere() throws CancelledTaskException, HyperDataException
    {
      call();
      return changesFound();
    }
  }

//---------------------------------------------------------------------------

  /**
   * Changes made here mean there is something to sync without asking the server: an entry that is new here,
   * as one created for a work is until its first sync, is such a change; one brought from the server is not.
   */
  @Test
  void changesMadeHereAreFoundBeforeTheServerIsAsked() throws CancelledTaskException, HyperDataException
  {
    TestHyperDB db = TestHyperDB.instance();

    try
    {
      MendeleyWrapper library = assertDoesNotThrow(() -> db.linkBibLibrary(LibraryType.ltMendeley, ""));

      MendeleyDocument.createForUnitTest(library, new JsonObj(), EntryType.etBook);

      ScanOnlyCheck check = new ScanOnlyCheck(library.getAllEntries());
      assertFalse(check.runHere(), "An entry brought from the server is no change made here");
      assertTrue(check.serverAsked, "With no changes made here, the server must be asked");

      library.addEntry(EntryType.etBook);

      check = new ScanOnlyCheck(library.getAllEntries());
      assertTrue(check.runHere(), "An entry new here is a change made here");
      assertFalse(check.serverAsked, "With changes made here, there is nothing to ask the server");
    }
    finally
    {
      TestHyperDB.closeIfOpen();  // Leave neither the linked library nor its entries for the next test class
    }
  }

//---------------------------------------------------------------------------

  /**
   * The scan runs while the program goes on, so an edit can clash with it. A clash must count as a change, so
   * that the sync runs instead of being skipped.
   */
  @Test
  void aClashWithTheScanCountsAsAChange() throws CancelledTaskException, HyperDataException
  {
    BibEntity clashing = (BibEntity) Proxy.newProxyInstance(BibEntity.class.getClassLoader(), new Class<?>[] { BibEntity.class }, (_, _, _) ->
    {
      throw new ConcurrentModificationException("Placeholder for an edit made during the scan");
    });

    ScanOnlyCheck check = new ScanOnlyCheck(List.of(clashing));

    assertTrue(check.runHere(), "A clash with the scan should count as a change");
    assertFalse(check.serverAsked, "A clash with the scan leaves nothing to ask the server");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

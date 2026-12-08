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

import static org.hypernomicon.util.Util.*;

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;

import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.bib.data.EntryType;
import org.hypernomicon.model.Exceptions.HDB_InternalError;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

import org.json.simple.parser.ParseException;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * How Zotero creators' names are read and written. Zotero keeps a creator's name in two fields, first
 * and last, or in one field, sent as {@code name} (as it usually keeps an organization).
 */
class ZoteroCreatorNameTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static TestHyperDB db;
  private static ZoteroWrapper zWrapper;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
    zWrapper = assertDoesNotThrow(() -> db.linkBibLibrary(LibraryType.ltZotero, ""));
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave neither the linked library nor the works created here for the next test class
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static ZoteroItem createBookEntry(JsonObj... creatorObjs)
  {
    JsonObj jData = null;

    try
    {
      jData = ZoteroWrapper.getTemplateInitIfNecessary(EntryType.etBook);
    }
    catch (IOException | ParseException | HDB_InternalError e)
    {
      fail("Error occurred while loading Zotero templates resource file: " + getThrowableMessage(e));
    }

    JsonArray creatorsArr = jData.getOrAddArray("creators");

    creatorsArr.clear();

    for (JsonObj creatorObj : creatorObjs)
      creatorsArr.add(creatorObj);

    return ZoteroItem.createForUnitTest(zWrapper, jData);
  }

//---------------------------------------------------------------------------

  private static JsonObj oneFieldAuthor(String name)
  {
    JsonObj creatorObj = new JsonObj();

    creatorObj.put("creatorType", "author");
    creatorObj.put("name", name);

    return creatorObj;
  }

//---------------------------------------------------------------------------

  private static JsonObj twoFieldAuthor(String firstName, String lastName)
  {
    JsonObj creatorObj = new JsonObj();

    creatorObj.put("creatorType", "author");
    creatorObj.put("firstName", firstName);
    creatorObj.put("lastName", lastName);

    return creatorObj;
  }

//---------------------------------------------------------------------------

  private static JsonArray exportCreatorsArray(ZoteroItem entry)
  {
    return assertDoesNotThrow(() -> JsonObj.parseJsonObj(entry.exportStandaloneJsonObj(true).toString()).getObj("data").getArray("creators"));
  }

//---------------------------------------------------------------------------

  private static void assertParts(String expectedFirst, String expectedLast, PersonName name)
  {
    assertEquals(expectedFirst, name.getFirst(), "First name");
    assertEquals(expectedLast , name.getLast (), "Last name" );
  }

//---------------------------------------------------------------------------

  private static void assertOneField(String expectedName, JsonObj creatorObj)
  {
    assertEquals(expectedName, creatorObj.getStrSafe("name"));
    assertFalse(creatorObj.containsKey("firstName"), "No first name field");
    assertFalse(creatorObj.containsKey("lastName" ), "No last name field" );
  }

//---------------------------------------------------------------------------

  private static void assertTwoFields(String expectedFirst, String expectedLast, JsonObj creatorObj)
  {
    assertEquals(expectedFirst, creatorObj.getStrSafe("firstName"));
    assertEquals(expectedLast , creatorObj.getStrSafe("lastName" ));
    assertFalse(creatorObj.containsKey("name"), "No one-field name");
  }

//---------------------------------------------------------------------------

  /**
   * A creator in one field is read whole, as a last name, and the entry is in step with the work made
   * from it.
   */
  @Test
  void creatorInOneFieldIsReadWhole()
  {
    ZoteroItem entry = createBookEntry(oneFieldAuthor("Alpha Bravo Institute"));

    HDT_Work work = db.createWorkForEntry(entry);

    assertParts("", "Alpha Bravo Institute", work.getAuthors().get(0).getName());
    assertTrue(entry.isSynced());
  }

//---------------------------------------------------------------------------

  /**
   * When an entry is uploaded because an author was added, the creators whose names did not change go
   * back as they came, in one field or in two (Zotero allows two fields with an empty first name), and
   * the new author, who has no first name, goes in one field.
   */
  @Test
  void unchangedCreatorsKeepTheirFieldsWhenUploaded()
  {
    ZoteroItem entry = createBookEntry(oneFieldAuthor("Alpha Bravo Institute"), twoFieldAuthor("", "Charlie"));

    HDT_Work work = db.createWorkForEntry(entry);

    work.getAuthors().add(new RecordAuthor(work, new PersonName("", "Delta Echo Society"), Roles.AUTHOR, Ternary.Unset));

    assertFalse(entry.isSynced());

    JsonArray creatorsArr = exportCreatorsArray(entry);

    assertEquals(3, creatorsArr.size());

    assertOneField ("Alpha Bravo Institute", creatorsArr.getObj(0));
    assertTwoFields("", "Charlie"          , creatorsArr.getObj(1));
    assertOneField ("Delta Echo Society"   , creatorsArr.getObj(2));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

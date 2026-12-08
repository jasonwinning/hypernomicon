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

package org.hypernomicon.query;

import static org.hypernomicon.bib.data.BibField.BibFieldEnum.*;
import static org.hypernomicon.model.HyperDB.BIB_FILE_NAME;
import static org.hypernomicon.model.HyperDB.XML_FILES_CHARSET;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.Query.ItemOperator.*;
import static org.hypernomicon.query.QueryTestRows.*;

import static org.junit.jupiter.api.Assertions.*;

import java.nio.file.Path;
import java.util.*;

import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.json.JsonObj;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

//---------------------------------------------------------------------------

/**
 * What "where bibliographic field" selects for works linked to entries in a reference manager library.
 * Only a database linked to such a library offers the query. The library is read from a library file the
 * way the application reads it when a database opens, with each entry in the JSON form that Zotero's or
 * Mendeley's web API gives it; only the data is made up. A linked work's title, DOI, URL, ISBNs, misc.
 * information, date and people are the work record's, so the entry's own values for those count for
 * nothing; the entry gives the rest, such as the publisher. WhereQueriesTest covers unlinked works.
 */
class WhereBibFieldLinkedQueryTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave neither the linked library nor the temporary root for the next test class
  }

//---------------------------------------------------------------------------

  /** A new work with the given title, linked to the entry with the given key, or to none if the key is null */
  private static HDT_Work newWork(String title, String entryKey)
  {
    HDT_Work work = TestHyperDB.instance().createNewBlankRecord(hdtWork);

    work.setName(title);

    if (entryKey != null)
      work.setBibEntryKey(entryKey);

    return work;
  }

//---------------------------------------------------------------------------

  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void eachOperatorReadsTheLinkedWorkOrItsEntry(LibraryType libType, @TempDir Path root) throws Exception
  {
    TestHyperDB db = TestHyperDB.instance();

    db.closeAndOpen(FilePath.of(root));
    db.xmlPath().createDirectories();

    FilePath bibFilePath = db.xmlPath(BIB_FILE_NAME);

    bibFilePath.saveCharSequenceAtomically(libraryFile(libType).toString(), XML_FILES_CHARSET);
    db.linkBibLibrary(libType, "", bibFilePath);

    // Alpha is linked to the kilo entry, a chapter whose own title and author differ from the work's; Bravo
    // to the mike entry, a book; Charlie to no entry. The november entry, with the same publisher as kilo,
    // is linked to no work.

    HDT_Person lima = db.createNewBlankRecord(hdtPerson);
    lima.setName(new PersonName("Lima", "Papa"));

    HDT_Work alpha   = newWork("Alpha work"  , "kilo"),
             bravo   = newWork("Bravo work"  , "mike"),
             charlie = newWork("Charlie work", null  );

    alpha.setDOI("10.1000/alpha");
    alpha.getAuthors().add(lima);

    assertSame(alpha, db.getBibEntryByKey("kilo").getWork(), "The kilo entry is not linked to Alpha.");

    List<OneRowCase> cases = new ArrayList<>();

    // The entry gives the publisher, volume, pages and container title. Only works are selected, so the
    // november entry, linked to none, adds nothing.

    cases.add(new OneRowCase("Publisher contains \"kilo\""          , whereBibFieldRow(bfPublisher     , itemOpContain   , textCell("kilo"      )), Set.of(alpha)));
    cases.add(new OneRowCase("Publisher is exactly \"MIKE HOUSE\""  , whereBibFieldRow(bfPublisher     , itemOpEqualTo   , textCell("MIKE HOUSE")), Set.of(bravo)));
    cases.add(new OneRowCase("Publisher doesn't contain \"kilo\""   , whereBibFieldRow(bfPublisher     , itemOpNotContain, textCell("kilo"      )), allExcept(hdtWork, alpha)));
    cases.add(new OneRowCase("Publisher is empty"                   , whereBibFieldRow(bfPublisher     , itemOpEmpty     , blankCell()           ), allExcept(hdtWork, alpha, bravo)));
    cases.add(new OneRowCase("Volume is exactly \"12\""             , whereBibFieldRow(bfVolume        , itemOpEqualTo   , textCell("12"        )), Set.of(alpha)));
    cases.add(new OneRowCase("Volume is not empty"                  , whereBibFieldRow(bfVolume        , itemOpNotEmpty  , blankCell()           ), Set.of(alpha)));
    cases.add(new OneRowCase("Page Numbers contains \"33\""         , whereBibFieldRow(bfPages         , itemOpContain   , textCell("33"        )), Set.of(alpha)));
    cases.add(new OneRowCase("Container Title contains \"handbook\"", whereBibFieldRow(bfContainerTitle, itemOpContain   , textCell("handbook"  )), Set.of(alpha)));

    // The title, people and DOI are the linked work's, not the entry's

    cases.add(new OneRowCase("Title contains \"alpha work\""        , whereBibFieldRow(bfTitle         , itemOpContain   , textCell("alpha work")), Set.of(alpha)));
    cases.add(new OneRowCase("Title contains \"zebra\""             , whereBibFieldRow(bfTitle         , itemOpContain   , textCell("zebra"     )), Set.of()));
    cases.add(new OneRowCase("Authors contains \"papa\""            , whereBibFieldRow(bfAuthors       , itemOpContain   , textCell("papa"      )), Set.of(alpha)));
    cases.add(new OneRowCase("Authors contains \"yankee\""          , whereBibFieldRow(bfAuthors       , itemOpContain   , textCell("yankee"    )), Set.of()));
    cases.add(new OneRowCase("DOI contains \"10.1000\""             , whereBibFieldRow(bfDOI           , itemOpContain   , textCell("10.1000"   )), Set.of(alpha)));

    // A work linked to no entry gives its own

    cases.add(new OneRowCase("Title contains \"charlie\""           , whereBibFieldRow(bfTitle         , itemOpContain   , textCell("charlie"   )), Set.of(charlie)));

    assertEquals(List.of(), failures(cases), libType.userFriendlyName);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A library file as the application writes one, with the same three entries for either library: kilo, a
   * chapter with a publisher, volume, pages, book title and an author of its own; mike, a book with a
   * publisher; and november, a book with kilo's publisher.
   */
  private static JsonObj libraryFile(LibraryType libType)
  {
    JsonObj libraryFile = new JsonObj();

    if (libType == LibraryType.ltZotero)
    {
      JsonObj kilo = zoteroItem("kilo", "bookSection", "Entry title zebra", "Kilo Press");

      kilo.getObj("data").put("volume"   , "12");
      kilo.getObj("data").put("pages"    , "33-44");
      kilo.getObj("data").put("bookTitle", "Lima handbook");

      JsonObj creator = new JsonObj();

      creator.put("creatorType", "author");
      creator.put("firstName"  , "Yankee");
      creator.put("lastName"   , "Creator");

      kilo.getObj("data").getOrAddArray("creators").add(creator);

      libraryFile.getOrAddArray("items").add(kilo);
      libraryFile.getOrAddArray("items").add(zoteroItem("mike"    , "book", "Entry title mike"    , "Mike House"));
      libraryFile.getOrAddArray("items").add(zoteroItem("november", "book", "Entry title november", "Kilo Press"));
    }
    else
    {
      JsonObj kilo = mendeleyDocument("kilo", "book_section", "Entry title zebra", "Kilo Press"), author = new JsonObj();

      kilo.put("volume", "12");
      kilo.put("pages" , "33-44");
      kilo.put("source", "Lima handbook");

      author.put("first_name", "Yankee");
      author.put("last_name" , "Creator");

      kilo.getOrAddArray("authors").add(author);

      libraryFile.getOrAddArray("documents").add(kilo);
      libraryFile.getOrAddArray("documents").add(mendeleyDocument("mike"    , "book", "Entry title mike"    , "Mike House"));
      libraryFile.getOrAddArray("documents").add(mendeleyDocument("november", "book", "Entry title november", "Kilo Press"));
    }

    return libraryFile;
  }

//---------------------------------------------------------------------------

  private static JsonObj zoteroItem(String key, String itemType, String title, String publisher)
  {
    JsonObj item = new JsonObj(), data = new JsonObj();

    data.put("key"      , key);
    data.put("version"  , 1L);
    data.put("itemType" , itemType);
    data.put("title"    , title);
    data.put("publisher", publisher);
    data.put("date"     , "2001");
    data.getOrAddArray("creators");

    item.put("key"    , key);
    item.put("version", 1L);
    item.put("data"   , data);

    return item;
  }

//---------------------------------------------------------------------------

  private static JsonObj mendeleyDocument(String id, String type, String title, String publisher)
  {
    JsonObj document = new JsonObj();

    document.put("id"           , id);
    document.put("type"         , type);
    document.put("title"        , title);
    document.put("publisher"    , publisher);
    document.put("year"         , 2001L);
    document.put("profile_id"   , "echo");
    document.put("last_modified", "2026-01-02T03:04:05.000Z");

    return document;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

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

import static org.hypernomicon.bib.data.BibField.BibFieldEnum.*;
import static org.hypernomicon.bib.data.EntryType.*;
import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.List;

import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.items.BibliographicDate;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.json.JsonObj;

import org.junit.jupiter.api.*;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

//---------------------------------------------------------------------------

/**
 * A sync gives a work linked to an entry the ISBNs of its own entry, both when it applies the server's version
 * of the entry and when it writes the merge dialog's result. Unlike an edit made here, it does not offer them to
 * the other works under the same topmost larger work: a sync goes through the entries in no set order, and the
 * outcome would depend on that order.
 */
class ISBNSyncTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A linked chapter, its entry, and the server's version of the entry, with the chapter's book and a second
   * chapter of the book
   */
  private record Fixture(BibEntry<?, ?> entry, JsonObj jServer, HDT_Work chapter, HDT_Work book, HDT_Work otherChapter) { }

//---------------------------------------------------------------------------

  private static final String TITLE    = "Example Chapter Title",
                              OLD_ISBN = "9780306406157",
                              NEW_ISBN = "9781861972712",
                              OLD_YEAR = "1999",
                              NEW_YEAR = "2001",
                              OLD_URL  = "https://example.com/old",
                              NEW_URL  = "https://example.com/new",
                              OLD_NOTE = "Old note",
                              NEW_NOTE = "New note";

  private static TestHyperDB db;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave neither the linked library nor the works created here for the next test class
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void setFields(BibEntry<?, ?> entry, String isbn, String year, String url, String note)
  {
    entry.setTitle(TITLE);
    entry.setMultiStr(bfISBNs, List.of(isbn));
    entry.setDate(BibliographicDate.fromUserStr(year));
    entry.setStr(bfURL, url);
    entry.setMultiStr(bfMisc, List.of(note));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The entry's data as the server would send it: a copy of the JSON the entry holds, which is in the
   * server's form, marked as an entry the server has
   */
  private static JsonObj asFromServer(BibEntry<?, ?> entry, LibraryType libType)
  {
    JsonObj jObj = entry.jObj.deepCopy();

    switch (libType)
    {
      case ltZotero   -> jObj.put("version", 1L);
      case ltMendeley -> jObj.put("last_modified", "2026-01-01T00:00:00.000Z");
    }

    return jObj;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static HDT_Work newWorkWithOldISBN()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.setISBNs(List.of(OLD_ISBN));

    return work;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A newly linked library of the given type with a chapter entry in sync with the server, linked to a work
   * under a book with a second chapter. All three works have OLD_ISBN; the server's version of the entry
   * has a new ISBN, year, URL and note.
   */
  private static Fixture newFixture(LibraryType libType)
  {
    LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection> lib = assertDoesNotThrow(() -> db.linkBibLibrary(libType, ""));

    BibEntry<?, ?> entry = lib.addEntry(etBookChapter);

    setFields(entry, NEW_ISBN, NEW_YEAR, NEW_URL, NEW_NOTE);
    JsonObj jServer = asFromServer(entry, libType);

    setFields(entry, OLD_ISBN, OLD_YEAR, OLD_URL, OLD_NOTE);
    entry.update(asFromServer(entry, libType), false, false);  // An entry the server has, not a new one

    HDT_Work chapter      = db.createWorkForEntry(entry),
             book         = newWorkWithOldISBN(),
             otherChapter = newWorkWithOldISBN();

    chapter     .setLargerWork(book.getID(), true);
    otherChapter.setLargerWork(book.getID(), true);

    assertEquals(List.of(OLD_ISBN), chapter.getISBNs());
    assertTrue(entry.isSynced());

    return new Fixture(entry, jServer, chapter, book, otherChapter);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Applying the server's version of the entry gives the chapter all of the server's values, and the
   * entry is then in sync. The book and the other chapter keep their ISBNs.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void serverVersionLeavesRelatedWorksAlone(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    fixture.entry().update(fixture.jServer(), true, false);

    assertEquals(List.of(NEW_ISBN), fixture.chapter().getISBNs());
    assertEquals(NEW_YEAR         , fixture.chapter().getYearStr());
    assertEquals(NEW_URL          , fixture.chapter().getURL());
    assertEquals(NEW_NOTE         , fixture.chapter().getMiscBib());
    assertTrue(fixture.entry().isSynced());

    assertEquals(List.of(OLD_ISBN), fixture.book        ().getISBNs());
    assertEquals(List.of(OLD_ISBN), fixture.otherChapter().getISBNs());

    assertTrue(fixture.entry().offerISBNsToRelatedWorks());
  }

//---------------------------------------------------------------------------

  /**
   * The merge dialog's result is written through writeWithoutISBNOffer, as LibraryWrapper.doMerge writes it:
   * the chapter takes the ISBNs, and the book and the other chapter keep theirs.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void mergeResultLeavesRelatedWorksAlone(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    fixture.entry().writeWithoutISBNOffer(() ->
    {
      assertFalse(fixture.entry().offerISBNsToRelatedWorks());

      fixture.entry().setMultiStr(bfISBNs, List.of(OLD_ISBN, NEW_ISBN));
    });

    assertEquals(List.of(OLD_ISBN, NEW_ISBN), fixture.chapter().getISBNs());

    assertEquals(List.of(OLD_ISBN), fixture.book        ().getISBNs());
    assertEquals(List.of(OLD_ISBN), fixture.otherChapter().getISBNs());

    assertTrue(fixture.entry().offerISBNsToRelatedWorks());
  }

//---------------------------------------------------------------------------

  /**
   * Writes that throw still end the scope, so that a later edit made here offers the ISBNs again.
   */
  @Test
  void failedWritesEndTheScope()
  {
    BibEntry<?, ?> entry = newFixture(LibraryType.ltZotero).entry();

    assertThrows(IllegalStateException.class, () -> entry.writeWithoutISBNOffer(() -> { throw new IllegalStateException(); }));

    assertTrue(entry.offerISBNsToRelatedWorks());
  }

//---------------------------------------------------------------------------

}

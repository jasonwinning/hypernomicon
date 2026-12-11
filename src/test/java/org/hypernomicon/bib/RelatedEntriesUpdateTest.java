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
import static org.hypernomicon.util.PopupDialog.DialogResult.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;

import org.hypernomicon.bib.BibEntry.BibEntryRelation;
import org.hypernomicon.bib.BibEntry.RelatedBibEntry;
import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.PopupRobot;

import org.junit.jupiter.api.*;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

//---------------------------------------------------------------------------

/**
 * Copying an entry's book data to related entries, as the Bibliography Manager's "Use this entry's book data"
 * button does (and as a new child entry takes its parent entry's): the fields are copied as one set, blanks
 * included, ISBNs among them, without offering the ISBNs to other works while copying; a copy that would clear
 * a field that has a value asks first. The button then offers the ISBNs once to the related works the copy did
 * not reach.
 */
class RelatedEntriesUpdateTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A book entry and a chapter entry, each linked to a work, and a second chapter work with no entry; both
   * chapter works are under the book's work
   */
  private record Fixture(BibEntry<?, ?> bookEntry, BibEntry<?, ?> chapterEntry, HDT_Work book, HDT_Work chapter, HDT_Work chapterWithoutEntry) { }

//---------------------------------------------------------------------------

  private static final String BOOK_TITLE          = "Example Book Title",
                              FORMER_BOOK_TITLE   = "Former Book Title",
                              CHAPTER_TITLE       = "Example Chapter Title",
                              PUBLISHER           = "Example Press",
                              FORMER_PUBLISHER    = "Former Press",
                              PLACE               = "Example City",
                              FORMER_PLACE        = "Former City",
                              EDITION             = "2",
                              FORMER_EDITION      = "1",
                              BOOK_ISBN           = "9781861972712",
                              FORMER_ISBN         = "9780306406157";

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

  @BeforeEach
  void clearPopups()
  {
    PopupRobot.clear();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void setBookData(BibEntry<?, ?> entry, String publisher, String place, String edition, String isbn)
  {
    entry.setStr(bfPublisher, publisher);
    entry.setStr(bfPubLoc, place);
    entry.setStr(bfEdition, edition);
    entry.setMultiStr(bfISBNs, List.of(isbn));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A newly linked library of the given type with a book entry and a chapter entry whose book data is all
   * different from the book's
   */
  private static Fixture newFixture(LibraryType libType)
  {
    LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection> lib = assertDoesNotThrow(() -> db.linkBibLibrary(libType, ""));

    BibEntry<?, ?> bookEntry    = lib.addEntry(etBook),
                   chapterEntry = lib.addEntry(etBookChapter);

    bookEntry.setTitle(BOOK_TITLE);
    setBookData(bookEntry, PUBLISHER, PLACE, EDITION, BOOK_ISBN);

    chapterEntry.setTitle(CHAPTER_TITLE);
    chapterEntry.setMultiStr(bfContainerTitle, List.of(FORMER_BOOK_TITLE));
    setBookData(chapterEntry, FORMER_PUBLISHER, FORMER_PLACE, FORMER_EDITION, FORMER_ISBN);

    HDT_Work book                = db.createWorkForEntry(bookEntry),
             chapter             = db.createWorkForEntry(chapterEntry),
             chapterWithoutEntry = db.createNewBlankRecord(hdtWork);

    chapterWithoutEntry.setISBNs(List.of(FORMER_ISBN));

    chapter            .setLargerWork(book.getID(), true);
    chapterWithoutEntry.setLargerWork(book.getID(), true);

    assertEquals(List.of(FORMER_ISBN), chapter.getISBNs());

    return new Fixture(bookEntry, chapterEntry, book, chapter, chapterWithoutEntry);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Copying the book's data to the chapter replaces all of the chapter's book data, ISBNs included, without
   * asking: nothing is cleared, and the ISBNs are not offered to other works, so the chapter work that has
   * no entry keeps its own.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void bookDataReachesTheChapter(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    assertTrue(fixture.bookEntry().updateRelatives(List.of(new RelatedBibEntry(BibEntryRelation.Child, fixture.chapterEntry()))));

    assertEquals(0, PopupRobot.getInvocationCount(), PopupRobot::getLastMessage);

    BibEntry<?, ?> chapterEntry = fixture.chapterEntry();

    assertEquals(BOOK_TITLE         , chapterEntry.getStr(bfContainerTitle));
    assertEquals(PUBLISHER          , chapterEntry.getStr(bfPublisher));
    assertEquals(PLACE              , chapterEntry.getStr(bfPubLoc));
    assertEquals(EDITION            , chapterEntry.getStr(bfEdition));
    assertEquals(List.of(BOOK_ISBN) , fixture.chapter().getISBNs());

    assertEquals(List.of(FORMER_ISBN), fixture.chapterWithoutEntry().getISBNs());
  }

//---------------------------------------------------------------------------

  /**
   * When the book entry has no publisher and no ISBNs, the copy would clear the chapter's, so it asks first,
   * naming the chapter and those two fields. Declining copies nothing at all, not even the fields that would
   * not be cleared; accepting copies everything, the blanks included.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void clearingAsksFirst(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    fixture.bookEntry().setStr(bfPublisher, "");
    fixture.book().setISBNs(List.of(), false);

    List<RelatedBibEntry> relatives = List.of(new RelatedBibEntry(BibEntryRelation.Child, fixture.chapterEntry()));
    BibEntry<?, ?> chapterEntry = fixture.chapterEntry();

    PopupRobot.enqueueResponses(mrNo);

    assertFalse(fixture.bookEntry().updateRelatives(relatives));

    assertEquals(1, PopupRobot.getInvocationCount());

    String msg = PopupRobot.getLastMessage();
    assertTrue(msg.contains(CHAPTER_TITLE + ": Publisher, ISBNs\n"), msg);

    assertEquals(FORMER_BOOK_TITLE    , chapterEntry.getStr(bfContainerTitle));
    assertEquals(FORMER_PUBLISHER     , chapterEntry.getStr(bfPublisher));
    assertEquals(FORMER_PLACE         , chapterEntry.getStr(bfPubLoc));
    assertEquals(List.of(FORMER_ISBN) , fixture.chapter().getISBNs());

    PopupRobot.enqueueResponses(mrYes);

    assertTrue(fixture.bookEntry().updateRelatives(relatives));

    assertEquals(2, PopupRobot.getInvocationCount());

    assertEquals(BOOK_TITLE, chapterEntry.getStr(bfContainerTitle));
    assertEquals(""        , chapterEntry.getStr(bfPublisher));
    assertEquals(PLACE     , chapterEntry.getStr(bfPubLoc));
    assertEquals(List.of() , fixture.chapter().getISBNs());

    assertEquals(List.of(FORMER_ISBN), fixture.chapterWithoutEntry().getISBNs());
  }

//---------------------------------------------------------------------------

  /**
   * A chapter entry with no container title would give the book an empty title, so copying the chapter's
   * book data to its parent asks first; declining leaves the book's title.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void parentTitleIsNotClearedWithoutAsking(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    fixture.chapterEntry().setMultiStr(bfContainerTitle, List.of());

    PopupRobot.enqueueResponses(mrNo);

    assertFalse(fixture.chapterEntry().updateRelatives(List.of(new RelatedBibEntry(BibEntryRelation.Parent, fixture.bookEntry()))));

    String msg = PopupRobot.getLastMessage();
    assertTrue(msg.contains(BOOK_TITLE + ": Title\n"), msg);

    assertEquals(BOOK_TITLE, fixture.book().name());
  }

//---------------------------------------------------------------------------

  /**
   * The button offers the book's ISBNs to the related works with other ISBNs. Before the copy those are both
   * chapters; after it, only the chapter work with no entry, which the copy did not reach. Once that work has
   * the book's ISBNs, there is nothing to offer.
   */
  @ParameterizedTest
  @EnumSource(LibraryType.class)
  void isbnsAreOfferedToWorksNotReached(LibraryType libType)
  {
    Fixture fixture = newFixture(libType);

    assertEquals(Set.of(fixture.chapter(), fixture.chapterWithoutEntry()), new HashSet<>(fixture.book   ().relatedWorks()));
    assertEquals(Set.of(fixture.book   (), fixture.chapterWithoutEntry()), new HashSet<>(fixture.chapter().relatedWorks()));

    assertEquals(Set.of(fixture.chapter(), fixture.chapterWithoutEntry()), new HashSet<>(fixture.book().relatedWorksWithOtherISBNs()));

    assertTrue(fixture.bookEntry().updateRelatives(List.of(new RelatedBibEntry(BibEntryRelation.Child, fixture.chapterEntry()))));

    assertEquals(List.of(fixture.chapterWithoutEntry()), fixture.book().relatedWorksWithOtherISBNs());

    fixture.chapterWithoutEntry().setISBNs(List.of(BOOK_ISBN), false);

    assertEquals(List.of(), fixture.book().relatedWorksWithOtherISBNs());
  }

//---------------------------------------------------------------------------

}

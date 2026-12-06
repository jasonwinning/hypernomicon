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
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.model.relations.RelationSet.RelationType.*;
import static org.hypernomicon.query.GeneralQueries.*;
import static org.hypernomicon.query.Query.ItemOperator.*;
import static org.hypernomicon.query.QueryTestRows.*;
import static org.hypernomicon.query.QueryType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;
import java.util.function.IntFunction;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.items.*;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.unities.KeyWork;
import org.hypernomicon.model.unities.MainText.DisplayItem;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.query.RecordQueryRun.RunRow;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What each operator selects in the "where" queries other than "where field": "where set of records
 * related by being", "where bibliographic field", "where key works" and "where displayed records".
 * Each case is one row on its own, run the way the Queries tab runs it, and its expected records
 * follow from what the operator says it does.
 */
class WhereQueriesTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<OneRowCase> cases = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Person lima  = db.createNewBlankRecord(hdtPerson),
               mike  = db.createNewBlankRecord(hdtPerson),
               romeo = db.createNewBlankRecord(hdtPerson);

    lima .setName(new PersonName("Lima" , "Papa"  ));
    mike .setName(new PersonName("Mike" , "Quebec"));
    romeo.setName(new PersonName("Romeo", "Sierra"));

    HDT_Work alpha   = db.createNewBlankRecord(hdtWork),
             bravo   = db.createNewBlankRecord(hdtWork),
             charlie = db.createNewBlankRecord(hdtWork);

    alpha.setName("Alpha Ölbaum");
    alpha.setURL("https://example.org/alpha");
    alpha.setDOI("10.1000/alpha");
    alpha.setMiscBib("kilo notes");
    alpha.setISBNs(List.of("9780306406157"));
    alpha.getAuthors().add(lima);

    bravo.setName("Bravo");
    bravo.setBibDate(BibliographicDate.fromYearStr("2005", false));
    bravo.largerWork.set(alpha);
    bravo.getAuthors().add(mike);
    bravo.setPersonRoles(mike, Roles.EDITOR);

    charlie.setName("Charlie");

    HDT_Debate delta   = db.createNewBlankRecord(hdtDebate),
               foxtrot = db.createNewBlankRecord(hdtDebate);

    delta  .setName("Delta debate"  );
    foxtrot.setName("Foxtrot debate");

    delta  .getMainText().setKeyWorksFromList(List.of(new KeyWork(alpha)));
    foxtrot.getMainText().setKeyWorksFromList(List.of(new KeyWork(bravo)));

    lima.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(delta)));

    // "Where set of records related by being": "Work(s) by this author" relates people to the works they
    // wrote, and the child works relation relates a work to the works whose larger work it is

    addCase("People where Work(s) by this author is or includes Alpha"     , whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpEqualTo   , recordCell(alpha)), Set.of(lima));
    addCase("People where Work(s) by this author excludes Alpha"           , whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpNotEqualTo, recordCell(alpha)), allExcept(hdtPerson, lima));
    addCase("People where Work(s) by this author contains \"bravo\""       , whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpContain   , textCell("bravo")), Set.of(mike));
    addCase("People where Work(s) by this author doesn't contain \"bravo\"", whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpNotContain, textCell("bravo")), allExcept(hdtPerson, mike));
    addCase("People where Work(s) by this author is empty"                 , whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpEmpty     , blankCell()      ), allExcept(hdtPerson, lima, mike));
    addCase("People where Work(s) by this author is not empty"             , whereRelativeRow(qtPersons, rtAuthorOfWork    , itemOpNotEmpty  , blankCell()      ), Set.of(lima, mike));
    addCase("Works where child works include Bravo"                        , whereRelativeRow(qtWorks  , rtParentWorkOfWork, itemOpEqualTo   , recordCell(bravo)), Set.of(alpha));

    // Any records: only people can be the object of "Work(s) by this author"

    addCase("Any records where Work(s) by this author contains \"alpha\""      , whereRelativeRow(qtAllRecords, rtAuthorOfWork, itemOpContain   , textCell("alpha")), Set.of(lima));
    addCase("Any records where Work(s) by this author doesn't contain \"zulu\"", whereRelativeRow(qtAllRecords, rtAuthorOfWork, itemOpNotContain, textCell("zulu" )), allExcept(hdtPerson));

    // "Where bibliographic field", for works not linked to a reference manager entry, which give the
    // date, people and ISBNs the work itself stores. Mike is Bravo's editor, not its author.

    addCase("Works where bibliographic Title contains \"olbaum\""          , whereBibFieldRow(bfTitle    , itemOpContain   , textCell("olbaum"       )), Set.of(alpha));
    addCase("Works where bibliographic Title is exactly \"bravo\""         , whereBibFieldRow(bfTitle    , itemOpEqualTo   , textCell(" BRAVO "      )), Set.of(bravo));
    addCase("Works where bibliographic Title is not \"bravo\""             , whereBibFieldRow(bfTitle    , itemOpNotEqualTo, textCell("bravo"        )), allExcept(hdtWork, bravo));
    addCase("Works where bibliographic URL doesn't contain \"alpha\""      , whereBibFieldRow(bfURL      , itemOpNotContain, textCell("alpha"        )), allExcept(hdtWork, alpha));
    addCase("Works where bibliographic DOI is empty"                       , whereBibFieldRow(bfDOI      , itemOpEmpty     , blankCell()              ), allExcept(hdtWork, alpha));
    addCase("Works where bibliographic DOI is not empty"                   , whereBibFieldRow(bfDOI      , itemOpNotEmpty  , blankCell()              ), Set.of(alpha));
    addCase("Works where bibliographic Date contains \"2005\""             , whereBibFieldRow(bfDate     , itemOpContain   , textCell("2005"         )), Set.of(bravo));
    addCase("Works where bibliographic Misc. Information contains \"kilo\"", whereBibFieldRow(bfMisc     , itemOpContain   , textCell("kilo"         )), Set.of(alpha));
    addCase("Works where bibliographic Authors contains \"papa\""          , whereBibFieldRow(bfAuthors  , itemOpContain   , textCell("papa"         )), Set.of(alpha));
    addCase("Works where bibliographic Authors contains \"quebec\""        , whereBibFieldRow(bfAuthors  , itemOpContain   , textCell("quebec"       )), Set.of());
    addCase("Works where bibliographic Editors contains \"quebec\""        , whereBibFieldRow(bfEditors  , itemOpContain   , textCell("quebec"       )), Set.of(bravo));
    addCase("Works where bibliographic ISBNs contains \"9780306406157\""   , whereBibFieldRow(bfISBNs    , itemOpContain   , textCell("9780306406157")), Set.of(alpha));
    addCase("Works where bibliographic Publisher is empty"                 , whereBibFieldRow(bfPublisher, itemOpEmpty     , blankCell()              ), allExcept(hdtWork));

    // "Where key works"

    addCase("Debates where key works include Alpha"                 , keyWorksRow(qtDebates   , QUERY_WHERE_KEY_WORKS, itemOpEqualTo   , alpha), Set.of(delta));
    addCase("Debates where key works exclude Alpha"                 , keyWorksRow(qtDebates   , QUERY_WHERE_KEY_WORKS, itemOpNotEqualTo, alpha), allExcept(hdtDebate, delta));
    addCase("Debates where key works are empty"                     , keyWorksRow(qtDebates   , QUERY_WHERE_KEY_WORKS, itemOpEmpty     , null ), allExcept(hdtDebate, delta, foxtrot));
    addCase("Debates where key works are not empty"                 , keyWorksRow(qtDebates   , QUERY_WHERE_KEY_WORKS, itemOpNotEmpty  , null ), Set.of(delta, foxtrot));
    addCase("Any records where key works include Bravo"             , keyWorksRow(qtAllRecords, QUERY_WHERE_KEY_WORKS, itemOpEqualTo   , bravo), Set.of(foxtrot));

    // "Where displayed records"

    addCase("People where displayed records include Delta debate"   , keyWorksRow(qtPersons, QUERY_WHERE_DISPLAYED_RECORDS, itemOpEqualTo   , delta), Set.of(lima));
    addCase("People where displayed records exclude Delta debate"   , keyWorksRow(qtPersons, QUERY_WHERE_DISPLAYED_RECORDS, itemOpNotEqualTo, delta), allExcept(hdtPerson, lima));
    addCase("People where displayed records are empty"              , keyWorksRow(qtPersons, QUERY_WHERE_DISPLAYED_RECORDS, itemOpEmpty     , null ), allExcept(hdtPerson, lima));
    addCase("People where displayed records are not empty"          , keyWorksRow(qtPersons, QUERY_WHERE_DISPLAYED_RECORDS, itemOpNotEmpty  , null ), Set.of(lima));
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static void addCase(String description, IntFunction<RunRow> row, Set<HDT_Record> expected)
  {
    cases.add(new OneRowCase(description, row, expected));
  }

//---------------------------------------------------------------------------

  @Test
  void eachOperatorSelectsTheRecordsItDescribes() throws CancelledTaskException, HyperDataException
  {
    assertEquals(List.of(), failures(cases));
  }

//---------------------------------------------------------------------------

}

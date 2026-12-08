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

import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.GeneralQueries.*;
import static org.hypernomicon.query.QueryTestRows.*;
import static org.hypernomicon.query.QueryType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;
import java.util.function.IntFunction;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.query.RecordQueryRun.RunRow;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What the general record queries select: names, any field, record type, a specified record, a phrase's
 * links, the queries about mentions, a search key's links, and descriptions pointing to missing files.
 * Each case is one row on its own, run the way the Queries tab runs it. The names are unusual words, since
 * an "any records" row also visits the records every new database starts with.
 */
class GeneralQueriesTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<OneRowCase> cases = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce() throws Exception
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Person lima = db.createNewBlankRecord(hdtPerson),
               mike = db.createNewBlankRecord(hdtPerson);

    lima.setName(new PersonName("Lima", "Quillfeather"));
    lima.setSearchKey("Quillfeather", false);
    mike.setName(new PersonName("Mike", "Vexmoor"));

    HDT_Work alpha   = db.createNewBlankRecord(hdtWork),
             bravo   = db.createNewBlankRecord(hdtWork),
             charlie = db.createNewBlankRecord(hdtWork);

    alpha.setName("Alpha Ölbaum");
    alpha.setSearchKey("Alphakey", false);

    bravo.setName("Bravo");
    bravo.setSearchKey("Bravokey", false);
    bravo.largerWork.set(alpha);
    bravo.getAuthors().add(mike);

    charlie.setName("Charlie");

    HDT_MiscFile golf = db.createNewBlankRecord(hdtMiscFile);
    golf.setName("Golf file");

    HDT_WorkFile xyzzy = db.createNewBlankRecord(hdtWorkFile);
    xyzzy.setName("Xyzzy notes");

    HDT_Debate delta         = db.createNewBlankRecord(hdtDebate),
               quillfeathers = db.createNewBlankRecord(hdtDebate),
               echo          = db.createNewBlankRecord(hdtDebate);

    delta        .setName("Delta debate");
    quillfeathers.setName("Quillfeather debate");
    echo         .setName("Echo debate");
    echo         .setSearchKey("Echokey", false);

    // A term with two concepts in the General glossary, the second under a sense of its own

    HDT_Term novalith = HDT_Term.create(db.glossaries.getByID(1));
    novalith.setName("Novalith");
    novalith.setSearchKey("Novalith", false);

    HDT_Concept novalithFirst  = novalith.concepts.getFirst(),
                novalithSecond = db.createNewBlankRecord(hdtConcept);

    novalith.concepts.add(novalithSecond);
    novalithSecond.glossary.set(db.glossaries.getByID(1));
    novalithSecond.sense.set(db.createNewBlankRecord(hdtConceptSense));

    // Alpha's description mentions Lima and shows the Golf file; Charlie's mentions Alpha and shows a file
    // that does not exist; the Delta debate's mentions Bravo; the Echo debate's mentions the Novalith term
    // and names the Echo debate itself; the first Novalith concept's definition names its own term

    alpha        .getMainText().setHtml("kilo; see Quillfeather &lt;misc-file id=\"" + golf.getID() + "\"&gt;");
    charlie      .getMainText().setHtml("on Alphakey &lt;misc-file id=\"9999\"&gt;");
    delta        .getMainText().setHtml("about Bravokey");
    echo         .getMainText().setHtml("on Novalith; see Echokey");
    novalithFirst.getMainText().setHtml("Novalith is a placeholder word.");

    // Names

    addCase("Any records with name containing \"quillfeather\"", textRow(qtAllRecords, QUERY_WITH_NAME_CONTAINING, "quillfeather"), Set.of(lima, quillfeathers));
    addCase("People with name containing \"quillfeather\""     , textRow(qtPersons   , QUERY_WITH_NAME_CONTAINING, "quillfeather"), Set.of(lima));
    addCase("Works with name containing \"olbaum\""            , textRow(qtWorks     , QUERY_WITH_NAME_CONTAINING, "olbaum"      ), Set.of(alpha));
    addCase("Any records with name containing \"xyzzy\""       , textRow(qtAllRecords, QUERY_WITH_NAME_CONTAINING, "xyzzy"       ), Set.of(xyzzy));
    addCase("Any records with name containing blank text"      , textRow(qtAllRecords, QUERY_WITH_NAME_CONTAINING, "  "          ), Set.of());

    // Any field: a row for one record type also searches the names of the records each record points to

    addCase("Works where any field contains \"kilo\""          , textRow(qtWorks     , QUERY_ANY_FIELD_CONTAINS, "kilo"   ), Set.of(alpha));
    addCase("Works where any field contains \"vexmoor\""       , textRow(qtWorks     , QUERY_ANY_FIELD_CONTAINS, "vexmoor"), Set.of(bravo));
    addCase("Works where any field contains \"olbaum\""        , textRow(qtWorks     , QUERY_ANY_FIELD_CONTAINS, "olbaum" ), Set.of(alpha, bravo));
    addCase("Any records where any field contains \"vexmoor\"" , textRow(qtAllRecords, QUERY_ANY_FIELD_CONTAINS, "vexmoor"), Set.of(mike));

    // Record type and a specified record

    addCase("Any records whose record type is debate", row(qtAllRecords, QUERY_RECORD_TYPE, typeCell(hdtDebate)), allExcept(hdtDebate));
    addCase("Show specified record Mike", recordRow(qtAllRecords, QUERY_RECORD_EQUALS, mike), Set.of(mike));

    // What a phrase would link to

    addCase("Records \"a talk by Quillfeather on Alphakey\" would link to", textRow(qtAllRecords, QUERY_ASSOCIATED_WITH_PHRASE, "a talk by Quillfeather on Alphakey"), Set.of(lima, alpha));
    addCase("Records \"nothing in particular\" would link to"             , textRow(qtAllRecords, QUERY_ASSOCIATED_WITH_PHRASE, "nothing in particular"             ), Set.of());

    // Mentions: in a description, in any text, of a work or its child works, and by a record. A
    // description that shows a misc. file mentions it.

    addCase("Any records with description linking to Lima"         , recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, lima ), Set.of(alpha));
    addCase("Any records with description linking to the Golf file", recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, golf ), Set.of(alpha));
    addCase("Any records with any text that would link to Lima"    , recordRow(qtAllRecords, QUERY_MATCHING_RECORD  , lima ), Set.of(alpha, quillfeathers));
    addCase("Any records with any text that would link to Alpha"   , recordRow(qtAllRecords, QUERY_MATCHING_RECORD  , alpha), Set.of(charlie));
    addCase("Any records with any text that would link to Alpha or its child works", row(qtAllRecords, QUERY_MATCHING_WORK_OR_SUBWORKS, recordCell(alpha)), Set.of(charlie, delta));
    addCase("Any records that are mentioned by Alpha"              , recordRow(qtAllRecords, QUERY_MENTIONED_BY     , alpha), Set.of(lima, golf));
    addCase("Any records that are mentioned by the Delta debate"   , recordRow(qtAllRecords, QUERY_MENTIONED_BY     , delta), Set.of(bravo));

    // A link through a term's key is a link to the term and to each of its concepts. A text naming
    // its own record, or a concept's definition naming its own term, is not a mention.

    addCase("Any records with description linking to the Novalith term"          , recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, novalith      ), Set.of(echo));
    addCase("Any records with description linking to the first Novalith concept" , recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, novalithFirst ), Set.of(echo));
    addCase("Any records with description linking to the second Novalith concept", recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, novalithSecond), Set.of(echo));
    addCase("Any records with description linking to the Echo debate"            , recordRow(qtAllRecords, QUERY_LINKING_TO_RECORD, echo          ), Set.of());
    addCase("Any records that are mentioned by the Echo debate"                  , recordRow(qtAllRecords, QUERY_MENTIONED_BY     , echo          ), Set.of(novalith, novalithFirst, novalithSecond));
    addCase("Any records that are mentioned by the first Novalith concept"       , recordRow(qtAllRecords, QUERY_MENTIONED_BY     , novalithFirst ), Set.of());

    // A search key's links

    addCase("Works with text linking to search key \"kilo\"", textRow(qtWorks, QUERY_MATCHING_STRING, "kilo"), Set.of(alpha));

    // Descriptions showing a file that does not exist

    addCase("Any records with an img tag pointing to a missing Misc. File record", row(qtAllRecords, QUERY_WITH_ORPHANED_IMG_REFS), Set.of(charlie));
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
  void eachQuerySelectsTheRecordsItDescribes() throws CancelledTaskException, HyperDataException
  {
    assertEquals(List.of(), failures(cases));
  }

//---------------------------------------------------------------------------

}

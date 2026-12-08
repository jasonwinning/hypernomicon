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

package org.hypernomicon.query.reports;

import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;

import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.unities.HDT_Hub;
import org.hypernomicon.model.unities.HDT_RecordWithMainText;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.wrappers.HyperTableRow;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What the "Dangling labels united to records with parent/child relationship" report lists: for each label
 * united with a problem/debate, a position, a note or a concept, every label united with one of that
 * record's parents (larger debates and positions, parent notes, parent concepts) that does not have it
 * anywhere under it. Each row names the parent label and the child label, and opens the parent label; its
 * second column gives the type and name of each pair of parent and child records united with them.
 */
class DanglingLabelsReportTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<HyperTableRow> rows = new ArrayList<>();
  private static final List<HDT_WorkLabel> expectedParents = new ArrayList<>();
  private static final List<List<String>> expectedTexts = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce() throws HyperDataException
  {
    TestHyperDB db = TestHyperDB.instance();

    // A debate under a debate, a position under that debate, a debate under that position, and a position
    // under that position, each united with a label that is not a sublabel of its parent's label

    HDT_Debate   kilo   = newLabeled(hdtDebate  , "Kilo"  ),
                 lima   = newLabeled(hdtDebate  , "Lima"  );
    HDT_Position oscar  = newLabeled(hdtPosition, "Oscar" );
    HDT_Debate   papa   = newLabeled(hdtDebate  , "Papa"  );
    HDT_Position quebec = newLabeled(hdtPosition, "Quebec");

    lima  .largerDebates  .add(kilo );
    oscar .largerDebates  .add(kilo );
    papa  .largerPositions.add(oscar);
    quebec.largerPositions.add(oscar);

    // A child whose label is already a sublabel of its parent's label is not listed

    HDT_Debate mike     = newLabeled(hdtDebate, "Mike"    ),
               november = newLabeled(hdtDebate, "November");

    november.largerDebates.add(mike);
    label(november).parentLabels.add(label(mike));

    // A child whose parent has no label, whether the parent is united with nothing or only with a note,
    // is not listed; nor is a child with no label

    HDT_Debate romeo     = newLabeled(hdtDebate, "Romeo" ),
               sierra    = newLabeled(hdtDebate, "Sierra"),
               unlabeled = db.createNewBlankRecord(hdtDebate),
               noteOnly  = db.createNewBlankRecord(hdtDebate),
               bare      = db.createNewBlankRecord(hdtDebate);

    HDT_Note note = db.createNewBlankRecord(hdtNote);

    unlabeled.setName("Unlabeled debate");
    noteOnly .setName("Debate united with a note");
    bare     .setName("Debate with no label under Kilo");
    note     .setName("Note united with a debate");

    HDT_Hub.uniteRecords(noteOnly, note, "");

    romeo .largerDebates.add(unlabeled);
    sierra.largerDebates.add(noteOnly );
    bare  .largerDebates.add(kilo     );

    // A child with two labeled parents is listed for the parent whose label lacks it, and not for the one
    // whose label has it

    HDT_Debate tango   = newLabeled(hdtDebate, "Tango"  ),
               uniform = newLabeled(hdtDebate, "Uniform"),
               victor  = newLabeled(hdtDebate, "Victor" );

    victor.largerDebates.add(tango  );
    victor.largerDebates.add(uniform);
    label(victor).parentLabels.add(label(tango));

    // A note under a note

    HDT_Note whiskey = newLabeled(hdtNote, "Whiskey"),
             xray    = newLabeled(hdtNote, "Xray"   );

    xray.parentNotes.add(whiskey);

    // A child united with a debate and a note, under a parent united with that debate's larger debate and
    // that note's parent note, is listed once, naming both pairs of records

    HDT_Debate yankee = newLabeled(hdtDebate, "Yankee"),
               zulu   = newLabeled(hdtDebate, "Zulu"  );

    HDT_Note yankeeNote = db.createNewBlankRecord(hdtNote),
             zuluNote   = db.createNewBlankRecord(hdtNote);

    HDT_Hub.uniteRecords(yankee, yankeeNote, "");
    HDT_Hub.uniteRecords(zulu  , zuluNote  , "");

    zulu    .largerDebates.add(yankee    );
    zuluNote.parentNotes  .add(yankeeNote);

    // A concept under a concept

    HDT_Concept alfa  = newLabeledConcept("Alfa" ),
                bravo = newLabeledConcept("Bravo");

    bravo.addParentConcept(alfa);

    // A child whose label is under its parent's label through another label, here a grouping label
    // united with nothing and reached through the child label's second parent, is not listed

    HDT_Debate charlie = newLabeled(hdtDebate, "Charlie"),
               echo    = newLabeled(hdtDebate, "Echo"   );

    HDT_WorkLabel delta   = db.createNewBlankRecord(hdtWorkLabel),
                  foxtrot = db.createNewBlankRecord(hdtWorkLabel);

    delta  .setName("Delta grouping label");
    foxtrot.setName("Foxtrot unrelated label");

    echo.largerDebates.add(charlie);

    delta.parentLabels.add(label(charlie));
    label(echo).parentLabels.add(foxtrot);
    label(echo).parentLabels.add(delta);

    expectRow(kilo   , lima  , united("problem/debate", kilo      , "problem/debate", lima  ));
    expectRow(kilo   , oscar , united("problem/debate", kilo      , "position"      , oscar ));
    expectRow(oscar  , papa  , united("position"      , oscar     , "problem/debate", papa  ));
    expectRow(oscar  , quebec, united("position"      , oscar     , "position"      , quebec));
    expectRow(uniform, victor, united("problem/debate", uniform   , "problem/debate", victor));
    expectRow(whiskey, xray  , united("note"          , whiskey   , "note"          , xray  ));
    expectRow(yankee , zulu  , united("problem/debate", yankee    , "problem/debate", zulu  ) + "; " +
                               united("note"          , yankeeNote, "note"          , zuluNote));
    expectRow(alfa   , bravo , united("concept"       , alfa      , "concept"       , bravo ));

    DanglingLabelsReportEngine engine = new DanglingLabelsReportEngine();
    engine.generate(null, null, null, null);
    rows.addAll(engine.getRows());
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static HDT_WorkLabel label(HDT_RecordWithMainText record) { return record.getHub().getLabel(); }

//---------------------------------------------------------------------------

  /** A new record of the given type, named after the given word, united with a new label named the word */
  private static <HDT_T extends HDT_RecordWithMainText> HDT_T newLabeled(RecordType type, String word) throws HyperDataException
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_T record = db.createNewBlankRecord(type);
    HDT_WorkLabel label = db.createNewBlankRecord(hdtWorkLabel);

    record.setName(word + " record");
    label .setName(word);

    HDT_Hub.uniteRecords(record, label, "");

    return record;
  }

//---------------------------------------------------------------------------

  /** The concept of a new term in the general glossary, united with a new label named the given word */
  private static HDT_Concept newLabeledConcept(String word) throws HyperDataException
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_WorkLabel label = db.createNewBlankRecord(hdtWorkLabel);

    term .setName(word + " term");
    label.setName(word);

    HDT_Concept concept = term.concepts.getFirst();

    HDT_Hub.uniteRecords(concept, label, "");

    return concept;
  }

//---------------------------------------------------------------------------

  /** Expects a row for the labels of the parent and child records, its second column reading as given */
  private static void expectRow(HDT_RecordWithMainText parent, HDT_RecordWithMainText child, String unitedRecords)
  {
    expectedParents.add(label(parent));
    expectedTexts.add(List.of("Parent: \"" + label(parent).name() + "\" Child: \"" + label(child).name() + '"', unitedRecords));
  }

//---------------------------------------------------------------------------

  /** How the second column names a parent record and a child record united with the labels */
  private static String united(String parentType, HDT_Record parent, String childType, HDT_Record child)
  {
    return "Parent " + parentType + ": \"" + parent.name() + "\" Child " + childType + ": \"" + child.name() + '"';
  }

//---------------------------------------------------------------------------

  @Test
  void listsEachParentLabelThatLacksAChildLabelWithTheUnitedRecords()
  {
    assertEquals(expectedTexts, rows.stream().map(row -> List.of(row.getText(0), row.getText(1))).toList());
  }

//---------------------------------------------------------------------------

  @Test
  void eachRowOpensTheParentLabel()
  {
    assertEquals(expectedParents, rows.stream().map(row -> HyperTableCell.<HDT_WorkLabel>getRecord(row.getCell(0))).toList());
  }

//---------------------------------------------------------------------------

}

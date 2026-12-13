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

package org.hypernomicon.view.populators;

import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.List;

import org.junit.jupiter.api.*;

import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.HDT_Person;
import org.hypernomicon.view.cellValues.HyperTableCell;

//---------------------------------------------------------------------------

/**
 * What becomes of a choice that is not a record, added to a populator's choices the way an author who
 * is only a name is, when the choices are rebuilt from the records of the populator's type
 */
class RecordByTypePopulatorTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String ADDED_TEXT = "Alpha Bravo Institute";

  private static TestHyperDB db;

  private RecordByTypePopulator populator;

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
    db.closeAndOpen();  // Leave no records behind for other test classes
  }

//---------------------------------------------------------------------------

  @BeforeEach
  void createPopulator()
  {
    populator = new RecordByTypePopulator();
    populator.setRecordType(hdtPerson);
    populator.populate(false);
  }

//---------------------------------------------------------------------------

  private static long countWithAddedText(List<? extends HyperTableCell> choices)
  {
    return choices.stream().filter(choice -> ADDED_TEXT.equals(HyperTableCell.getCellText(choice))).count();
  }

//---------------------------------------------------------------------------

  /**
   * When a record is created and the choices are rebuilt to include it, an added choice stays: after
   * the records and before the blank choice, where it was added
   */
  @Test
  void addedChoiceStaysWhenChoicesAreRebuilt()
  {
    HyperTableCell added = populator.addEntry(ADDED_TEXT);

    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    person.setName(new PersonName("Charlie", "Delta"));

    populator.setChanged();

    List<? extends HyperTableCell> choices = populator.populate(false);

    assertTrue(choices.stream().anyMatch(choice -> choice.getID() == person.getID()), "The rebuilt choices should include the new record");

    assertSame(added, choices.get(choices.size() - 2));
    assertTrue(HyperTableCell.isEmpty(choices.getLast()));
  }

//---------------------------------------------------------------------------

  /** However many times the choices are rebuilt, an added choice is listed once */
  @Test
  void addedChoiceIsListedOnceAfterRepeatedRebuilds()
  {
    populator.addEntry(ADDED_TEXT);

    populator.populate(true);

    assertEquals(1, countWithAddedText(populator.populate(true)));
  }

//---------------------------------------------------------------------------

  /** A choice added for one record type is not carried over to the choices of another */
  @Test
  void addedChoiceIsDroppedWhenRecordTypeChanges()
  {
    populator.addEntry(ADDED_TEXT);

    populator.setRecordType(hdtInstitution);

    assertEquals(0, countWithAddedText(populator.populate(false)));
  }

//---------------------------------------------------------------------------

  /** Clearing the populator, as clearing its table does, drops the added choices */
  @Test
  void addedChoiceIsDroppedWhenPopulatorIsCleared()
  {
    populator.addEntry(ADDED_TEXT);

    populator.clear();
    populator.setRecordType(hdtPerson);

    assertEquals(0, countWithAddedText(populator.populate(false)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

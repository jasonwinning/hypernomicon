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

import org.hypernomicon.HyperTask;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.*;
import org.hypernomicon.util.FxTestUtil;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.wrappers.HyperTableRow;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What the "Duplicate authors" report lists: one row for each pair of likely duplicates the person matcher
 * finds (its matching rules are PersonDupTest's subject), giving each side's name, as a cell holding the
 * person record when there is one, and the work it is an author of. The names are unusual, since every new
 * database starts with some records.
 */
class DupAuthorsReportTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<List<String>> expectedRows = new ArrayList<>();
  private static final List<HyperTableRow> rows = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce() throws CancelledTaskException
  {
    FxTestUtil.initJfx();  // The report updates its task's progress, which goes through the FX thread

    // An author with no person record and a person record of the same name, each on a work of its own.
    // The person record is an author of a third work too, and the pair is still listed once.

    HDT_Person zebediah = newPerson("Zebediah", "Quillon");

    HDT_Work zebOne   = newWork("Zebediah report work one"),
             zebTwo   = newWork("Zebediah report work two"),
             zebThree = newWork("Zebediah report work three");

    addNameOnlyAuthor(zebOne, "Zebediah", "Quillon");

    zebTwo  .getAuthors().add(zebediah);
    zebThree.getAuthors().add(zebediah);

    // An author with no person record and a person record of the same name that is no work's author

    HDT_Person xanthe = newPerson("Xanthe", "Vortigern");
    HDT_Work xanWork = newWork("Xanthe report work");
    addNameOnlyAuthor(xanWork, "Xanthe", "Vortigern");

    // Two authors with no person records and the same name, on different works

    HDT_Work yolOne = newWork("Yolanda report work one"),
             yolTwo = newWork("Yolanda report work two");

    addNameOnlyAuthor(yolOne, "Yolanda", "Brightwater");
    addNameOnlyAuthor(yolTwo, "Yolanda", "Brightwater");

    // Two authors with the same name on one work are not listed

    HDT_Work wilWork = newWork("Wilhelmina report work");
    addNameOnlyAuthor(wilWork, "Wilhelmina", "Ostrander");
    addNameOnlyAuthor(wilWork, "Wilhelmina", "Ostrander");

    expectedRows.add(List.of(text("Quillon, Zebediah"   ), recordCell(zebOne , zebOne .defaultChoiceText()), recordCell(zebediah, "Quillon, Zebediah"), recordCell(zebTwo, zebTwo.defaultChoiceText())));
    expectedRows.add(List.of(text("Vortigern, Xanthe"   ), recordCell(xanWork, xanWork.defaultChoiceText()), recordCell(xanthe  , "Vortigern, Xanthe"), text("")                                      ));
    expectedRows.add(List.of(text("Brightwater, Yolanda"), recordCell(yolOne , yolOne .defaultChoiceText()), text("Brightwater, Yolanda"             ), recordCell(yolTwo, yolTwo.defaultChoiceText())));

    DupAuthorsReportEngine engine = new DupAuthorsReportEngine();

    engine.generate(new HyperTask("DupAuthorsReportTest", "Testing...") { @Override protected void call() { } }, null, null, null);

    rows.addAll(engine.getRows());
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static String text(String text)                          { return "text: " + text; }
  private static String recordCell(HDT_Record record, String text) { return record.getType().name() + ' ' + record.getID() + ": " + text; }

//---------------------------------------------------------------------------

  private static HDT_Person newPerson(String first, String last)
  {
    HDT_Person person = TestHyperDB.instance().createNewBlankRecord(hdtPerson);
    person.setName(new PersonName(first, last));
    return person;
  }

//---------------------------------------------------------------------------

  private static HDT_Work newWork(String title)
  {
    HDT_Work work = TestHyperDB.instance().createNewBlankRecord(hdtWork);
    work.setName(title);
    return work;
  }

//---------------------------------------------------------------------------

  private static void addNameOnlyAuthor(HDT_Work work, String first, String last)
  {
    work.getAuthors().add(new RecordAuthor(work, new PersonName(first, last), Roles.AUTHOR, Ternary.Unset));
  }

//---------------------------------------------------------------------------

  /** A cell as {@link #text text} or {@link #recordCell recordCell} describes it */
  private static String describe(HyperTableCell cell)
  {
    HDT_Record record = HyperTableCell.getRecord(cell);

    return record == null ? text(HyperTableCell.getCellText(cell)) : recordCell(record, HyperTableCell.getCellText(cell));
  }

//---------------------------------------------------------------------------

  @Test
  void listsEachPairOnceWithItsNamesAndWorks()
  {
    assertEquals(expectedRows, rows.stream().map(row -> List.of(describe(row.getCell(1)), describe(row.getCell(2)), describe(row.getCell(3)), describe(row.getCell(4)))).toList());
  }

//---------------------------------------------------------------------------

}

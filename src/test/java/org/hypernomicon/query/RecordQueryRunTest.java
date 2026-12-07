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

import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.GeneralQueries.*;
import static org.hypernomicon.query.Query.ItemOperator.*;
import static org.hypernomicon.query.QueryTestRows.*;
import static org.hypernomicon.query.QueryType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.text.ParseException;
import java.util.*;
import java.util.function.IntFunction;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.query.RecordQueryRun.RunRow;
import org.hypernomicon.util.boolEvaluator.BoolExpression;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * The rows of a query tab must not affect one another: a run's results must be exactly what each row
 * selects on its own, combined with And, Or or a custom expression. Each row of the catalog below is
 * checked alone, and then in every combination of two and three rows, through {@link RecordQueryRun},
 * the steps the Queries tab runs.
 */
class RecordQueryRunTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of the catalog, made fresh for each run as a query tab makes its rows, with the records it
   * selects on its own.
   */
  private record CatalogRow(String description, int queryID, IntFunction<RunRow> runRowForNumber, Set<HDT_Record> expected) { }

  private static final List<CatalogRow> catalog = new ArrayList<>();

  private static final String OR_THEN_AND = "(1 or 2) and 3",
                              AND_THEN_OR = "1 or (2 and 3)";

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Person lima = newPerson("Alpha", "Lima"),
               mike = newPerson("Bravo", "Mike");

    HDT_Work alphaKilo  = newWork("Alpha kilo" , lima),
             bravoKilo  = newWork("Bravo kilo" , mike),
             alphaBravo = newWork("Alpha bravo", lima, mike),
             charlie    = newWork("Charlie");

    addRow("Works with name containing \"alpha\"" , QUERY_WITH_NAME_CONTAINING, textRow(qtWorks  , QUERY_WITH_NAME_CONTAINING, "alpha"), alphaKilo, alphaBravo);
    addRow("Works with name containing \"bravo\"" , QUERY_WITH_NAME_CONTAINING, textRow(qtWorks  , QUERY_WITH_NAME_CONTAINING, "bravo"), bravoKilo, alphaBravo);
    addRow("People with name containing \"alpha\"", QUERY_WITH_NAME_CONTAINING, textRow(qtPersons, QUERY_WITH_NAME_CONTAINING, "alpha"), lima);

    addRow("Works where Title contains \"kilo\""       , QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagTitle , itemOpContain   , textCell("kilo"   )), alphaKilo , bravoKilo);
    addRow("Works where Title contains \"bravo\""      , QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagTitle , itemOpContain   , textCell("bravo"  )), bravoKilo , alphaBravo);
    addRow("Works where Title doesn't contain \"kilo\"", QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagTitle , itemOpNotContain, textCell("kilo"   )), alphaBravo, charlie);
    addRow("Works where Title is exactly \"charlie\""  , QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagTitle , itemOpEqualTo   , textCell("charlie")), charlie);
    addRow("Works where Author is or includes Lima"    , QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagAuthor, itemOpEqualTo   , recordCell(lima)   ), alphaKilo , alphaBravo);
    addRow("Works where Author is not empty"           , QUERY_WHERE_FIELD, whereFieldRow(qtWorks, tagAuthor, itemOpNotEmpty  , blankCell()        ), alphaKilo , bravoKilo, alphaBravo);

    addRow("Works with text linking to search key \"kilo\""   , QUERY_MATCHING_STRING, textRow(qtWorks, QUERY_MATCHING_STRING, "kilo"   ), alphaKilo, bravoKilo);
    addRow("Works with text linking to search key \"charlie\"", QUERY_MATCHING_STRING, textRow(qtWorks, QUERY_MATCHING_STRING, "charlie"), charlie);

    addRow("Show specified record Lima", QUERY_RECORD_EQUALS, recordRow(qtAllRecords, QUERY_RECORD_EQUALS, lima), lima);
    addRow("Show specified record Mike", QUERY_RECORD_EQUALS, recordRow(qtAllRecords, QUERY_RECORD_EQUALS, mike), mike);

    addRow("List all people", QUERY_LIST_ALL, row(qtPersons, QUERY_LIST_ALL), db.records(hdtPerson).toArray(HDT_Record[]::new));

    // A row for works should also search the names of the authors with HDT_Person records

    addRow("Works where any field contains \"lima\"", QUERY_ANY_FIELD_CONTAINS, textRow(qtWorks, QUERY_ANY_FIELD_CONTAINS, "lima"), alphaKilo, alphaBravo);
    addRow("Works where any field contains \"mike\"", QUERY_ANY_FIELD_CONTAINS, textRow(qtWorks, QUERY_ANY_FIELD_CONTAINS, "mike"), bravoKilo, alphaBravo);
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static void addRow(String description, int queryID, IntFunction<RunRow> runRowForNumber, HDT_Record... expected)
  {
    catalog.add(new CatalogRow(description, queryID, runRowForNumber, Set.of(expected)));
  }

//---------------------------------------------------------------------------

  private static HDT_Person newPerson(String firstName, String lastName)
  {
    HDT_Person person = TestHyperDB.instance().createNewBlankRecord(hdtPerson);
    person.setName(new PersonName(firstName, lastName));
    return person;
  }

//---------------------------------------------------------------------------

  private static HDT_Work newWork(String title, HDT_Person... authors)
  {
    HDT_Work work = TestHyperDB.instance().createNewBlankRecord(hdtWork);
    work.setName(title);

    for (HDT_Person author : authors)
      work.getAuthors().add(author);

    return work;
  }

//---------------------------------------------------------------------------

  private static Set<HDT_Record> union(Set<HDT_Record> first, Set<HDT_Record> second)
  {
    Set<HDT_Record> result = new HashSet<>(first);
    result.addAll(second);
    return result;
  }

  private static Set<HDT_Record> intersection(Set<HDT_Record> first, Set<HDT_Record> second)
  {
    Set<HDT_Record> result = new HashSet<>(first);
    result.retainAll(second);
    return result;
  }

//---------------------------------------------------------------------------

  /** Runs the rows and adds a line to {@code failures} if they do not select exactly the expected records. */
  private static void check(List<CatalogRow> rows, String logic, BoolExpression customLogic, boolean orLogic, Set<HDT_Record> expected, List<String> failures)
      throws CancelledTaskException, HyperDataException
  {
    Set<HDT_Record> actual = run(rows.stream().map(CatalogRow::runRowForNumber).toList(), customLogic, orLogic);

    if (actual.equals(expected)) return;

    failures.add(rows.stream().map(CatalogRow::description).toList() + " with " + logic + ": expected " + names(expected) + ", got " + names(actual));
  }

//---------------------------------------------------------------------------

  @Test
  void eachCatalogRowAloneSelectsItsExpectedRecords() throws CancelledTaskException, HyperDataException
  {
    List<String> failures = new ArrayList<>();

    for (CatalogRow row : catalog)
      check(List.of(row), "no other row", null, false, row.expected, failures);

    assertEquals(List.of(), failures);
  }

//---------------------------------------------------------------------------

  /**
   * If two rows of the same query selected the same records, a run where they interfered could still give
   * the right results.
   */
  @Test
  void rowsOfTheSameQuerySelectDifferentRecords()
  {
    for (CatalogRow first : catalog)
      for (CatalogRow second : catalog)
        if ((first != second) && (first.queryID == second.queryID))
          assertNotEquals(first.expected, second.expected, "\"" + first.description + "\" and \"" + second.description + "\" select the same records.");
  }

//---------------------------------------------------------------------------

  @Test
  void eachPairOfRowsSelectsWhatTheRowsSelectAlone() throws CancelledTaskException, HyperDataException
  {
    List<String> failures = new ArrayList<>();
    int runCount = 0;

    for (CatalogRow first : catalog)
      for (CatalogRow second : catalog)
      {
        List<CatalogRow> rows = List.of(first, second);

        check(rows, "And", null, false, intersection(first.expected, second.expected), failures);
        check(rows, "Or" , null, true , union       (first.expected, second.expected), failures);
        runCount += 2;
      }

    assertEquals(List.of(), failures.stream().limit(10).toList(), failures.size() + " of " + runCount + " runs selected the wrong records; the first 10 are listed.");
  }

//---------------------------------------------------------------------------

  @Test
  void eachTripleOfRowsSelectsWhatTheRowsSelectAlone() throws CancelledTaskException, HyperDataException, ParseException
  {
    BoolExpression orThenAnd = BoolExpression.create(OR_THEN_AND),
                   andThenOr = BoolExpression.create(AND_THEN_OR);

    List<String> failures = new ArrayList<>();
    int runCount = 0;

    for (CatalogRow first : catalog)
      for (CatalogRow second : catalog)
        for (CatalogRow third : catalog)
        {
          if ((first == second) || (first == third) || (second == third)) continue;

          List<CatalogRow> rows = List.of(first, second, third);
          Set<HDT_Record> e1 = first.expected, e2 = second.expected, e3 = third.expected;

          check(rows, "And"      , null     , false, intersection(intersection(e1, e2), e3), failures);
          check(rows, "Or"       , null     , true , union       (union       (e1, e2), e3), failures);
          check(rows, OR_THEN_AND, orThenAnd, false, intersection(union       (e1, e2), e3), failures);
          check(rows, AND_THEN_OR, andThenOr, false, union       (e1, intersection(e2, e3)), failures);
          runCount += 4;
        }

    assertEquals(List.of(), failures.stream().limit(10).toList(), failures.size() + " of " + runCount + " runs selected the wrong records; the first 10 are listed.");
  }

//---------------------------------------------------------------------------

}

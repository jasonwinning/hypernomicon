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
import static org.hypernomicon.query.GeneralQueries.*;
import static org.hypernomicon.query.QueryType.*;
import static org.hypernomicon.query.WorkQueries.QUERY_WHERE_BIB_FIELD;
import static org.hypernomicon.query.ui.QueryCtrlr.OPERAND_3_COL_NDX;
import static org.hypernomicon.query.ui.QueryCtrlr.QUERY_TYPE_COL_NDX;
import static org.hypernomicon.view.cellValues.HyperTableCell.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;
import java.util.function.BiFunction;
import java.util.function.IntFunction;

import org.hypernomicon.bib.data.BibField.BibFieldEnum;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.records.HDT_Record;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.model.relations.RelationSet.RelationType;
import org.hypernomicon.query.Query.ItemOperator;
import org.hypernomicon.query.RecordQueryRun.RunRow;
import org.hypernomicon.util.boolEvaluator.BoolExpression;
import org.hypernomicon.view.cellValues.*;
import org.hypernomicon.view.populators.*;
import org.hypernomicon.view.wrappers.HyperTableRow;

import javafx.collections.FXCollections;
import javafx.concurrent.Worker.State;

//---------------------------------------------------------------------------

/**
 * Builds the rows of a query tab the way the tab does, outside any table, and runs them through
 * {@link RecordQueryRun}. Each row is made by a function of its row number, so that every run gets
 * new rows with query instances of their own, as a query tab's rows have.
 */
final class QueryTestRows
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** A query of one row, with the records it should select */
  record OneRowCase(String description, IntFunction<RunRow> row, Set<HDT_Record> expected) { }

//---------------------------------------------------------------------------

  private QueryTestRows() { throw new UnsupportedOperationException("Instantiation is not allowed."); }

//---------------------------------------------------------------------------

  static HyperTableCell textCell(String text)         { return new GenericNonRecordHTC(text, hdtNone); }
  static HyperTableCell recordCell(HDT_Record record) { return new RecordHTC(record, record.defaultCellText()); }
  static HyperTableCell blankCell()                   { return GenericNonRecordHTC.blankCell; }
  static HyperTableCell typeCell(RecordType type)     { return new GenericNonRecordHTC("", type); }

  static List<String> names(Collection<? extends HDT_Record> records) { return records.stream().map(HDT_Record::defaultCellText).sorted().toList(); }

  /** Every record of the type except the given ones */
  static Set<HDT_Record> allExcept(RecordType type, HDT_Record... excluded) { return allExcept(List.of(type), excluded); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Every record of the types except the given ones */
  static Set<HDT_Record> allExcept(List<RecordType> types, HDT_Record... excluded)
  {
    Set<HDT_Record> records = new HashSet<>();

    types.forEach(type -> records.addAll(TestHyperDB.instance().records(type)));
    List.of(excluded).forEach(records::remove);

    return records;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of a query tab, outside any table, with the query type its query reads when the row's operands
   * are set up.
   */
  static HyperTableRow rowOutsideTable(QueryType queryType)
  {
    List<HyperTableCell> cells = new ArrayList<>(Collections.nCopies(OPERAND_3_COL_NDX + 1, blankCell()));
    cells.set(QUERY_TYPE_COL_NDX, new GenericNonRecordHTC(queryType.getCode(), queryType.getCaption(), queryType.getRecordType()));

    return new HyperTableRow(FXCollections.observableArrayList(cells), null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** A row of the query with the given operands, for a query that sets up nothing from them before a run */
  static IntFunction<RunRow> row(QueryType queryType, int queryID, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
  {
    return rowNumber -> new RunRow(rowNumber, rowOutsideTable(queryType), queryType, QueryRegistry.newInstance(queryID), op1, op2, op3);
  }

  // Rows of a query given fewer than three operands: the operands left out are blank

  static IntFunction<RunRow> row(QueryType queryType, int queryID)                                         { return row(queryType, queryID, blankCell(), blankCell(), blankCell()); }
  static IntFunction<RunRow> row(QueryType queryType, int queryID, HyperTableCell op1)                     { return row(queryType, queryID, op1        , blankCell(), blankCell()); }
  static IntFunction<RunRow> row(QueryType queryType, int queryID, HyperTableCell op1, HyperTableCell op2) { return row(queryType, queryID, op1        , op2        , blankCell()); }

  /** A row of a query whose first operand is text, such as "with name containing" */
  static IntFunction<RunRow> textRow(QueryType queryType, int queryID, String text) { return row(queryType, queryID, textCell(text)); }

  /** A row of a query whose first operand is a record type and whose second is a record of that type, such as "show specified record" */
  static IntFunction<RunRow> recordRow(QueryType queryType, int queryID, HDT_Record record) { return row(queryType, queryID, typeCell(record.getType()), recordCell(record)); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of a query whose second operand is an operator from the list the row's own query instance builds
   * once the first operand is chosen, as in a query tab.
   * @param chooseOp1 Sets up the first operand's list for the row, as the query's initRow does, and returns
   *                  the choice
   */
  private static IntFunction<RunRow> operatorRow(QueryType queryType, int queryID, BiFunction<HyperTableRow, VariablePopulator, HyperTableCell> chooseOp1,
                                                 ItemOperator operator, HyperTableCell op3)
  {
    return rowNumber ->
    {
      HyperTableRow row = rowOutsideTable(queryType);
      Query<?> query = QueryRegistry.newInstance(queryID);
      VariablePopulator vp1 = new VariablePopulator(), vp2 = new VariablePopulator(), vp3 = new VariablePopulator();

      HyperTableCell op1 = chooseOp1.apply(row, vp1);

      query.op1Change(op1, row, vp1, vp2, vp3);

      HyperTableCell op2 = vp2.getChoiceByID(row, operator.favID);
      assertEquals(operator.favID, getCellID(op2), query.getDescription() + " offers no operator " + operator + " for " + getCellText(op1) + '.');

      return new RunRow(rowNumber, row, queryType, query, op1, op2, op3);
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Gives the row the first operand's list and returns the choice with the given ID from it */
  private static HyperTableCell choose(HyperTableRow row, VariablePopulator vp1, Populator choices, int id, String choiceDesc)
  {
    vp1.setPopulator(row, choices);

    HyperTableCell choice = vp1.getChoiceByID(row, id);
    assertEquals(id, getCellID(choice), choiceDesc + " is not among the choices.");

    return choice;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** A row of "where field": the field is a choice from the field list for the query type */
  static IntFunction<RunRow> whereFieldRow(QueryType queryType, Tag tag, ItemOperator operator, HyperTableCell op3)
  {
    return operatorRow(queryType, QUERY_WHERE_FIELD, (row, vp1) -> choose(row, vp1, new TagItemPopulator(queryType.getRecordType()), tag.num,
                                                                         "The " + tag.header + " field of " + queryType.getCaption()), operator, op3);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of "where set of records related by being": the relation is a choice from the list of relations
   * whose object is of the query type, and the records it relates are its subjects
   */
  static IntFunction<RunRow> whereRelativeRow(QueryType queryType, RelationType relType, ItemOperator operator, HyperTableCell op3)
  {
    return operatorRow(queryType, QUERY_WHERE_RELATIVE, (row, vp1) -> choose(row, vp1, new RelationPopulator(queryType.getRecordType()), relType.getCode(),
                                                                            "The relation \"" + relType.getTitle() + "\" for " + queryType.getCaption()), operator, op3);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of "where bibliographic field", which is for works; the field's cell is made the way the query's
   * initRow makes its field list
   */
  static IntFunction<RunRow> whereBibFieldRow(BibFieldEnum field, ItemOperator operator, HyperTableCell op3)
  {
    assertNotEquals(bfWorkType, field, "The field list leaves out the work type.");

    return operatorRow(qtWorks, QUERY_WHERE_BIB_FIELD, (_, _) -> new GenericNonRecordHTC(field.ordinal(), field.getUserFriendlyName(), hdtWork), operator, op3);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of "where key works" or "where displayed records", whose first operand is the operator, chosen
   * from the list the row's own query instance builds in initRow. The record to include or exclude is the
   * third operand, after its record type; leave it null for the empty and not empty operators.
   */
  static IntFunction<RunRow> keyWorksRow(QueryType queryType, int queryID, ItemOperator operator, HDT_Record record)
  {
    return rowNumber ->
    {
      HyperTableRow row = rowOutsideTable(queryType);
      Query<?> query = QueryRegistry.newInstance(queryID);
      VariablePopulator vp1 = new VariablePopulator(), vp2 = new VariablePopulator(), vp3 = new VariablePopulator();

      query.initRow(row, vp1, vp2, vp3);

      HyperTableCell op1 = vp1.getChoiceByID(row, operator.favID);
      assertEquals(operator.favID, getCellID(op1), query.getDescription() + " offers no operator " + operator + '.');

      return record == null ?
        new RunRow(rowNumber, row, queryType, query, op1, blankCell(), blankCell())
      :
        new RunRow(rowNumber, row, queryType, query, op1, new GenericNonRecordHTC("", record.getType()), recordCell(record));
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Runs the rows as one query tab run, in the order given, and returns the records they select. */
  static Set<HDT_Record> run(List<IntFunction<RunRow>> rows, BoolExpression customLogic, boolean orLogic) throws CancelledTaskException, HyperDataException
  {
    List<RunRow> runRows = new ArrayList<>();

    for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
      runRows.add(rows.get(rowNdx).apply(rowNdx + 1));

    RecordQueryRun run = new RecordQueryRun(runRows);
    Set<HDT_Record> selected = new HashSet<>();

    run.evaluate(customLogic, orLogic, () -> { }, selected::add);
    run.cleanup(State.SUCCEEDED);

    return selected;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Runs each case alone and returns a line for each case that does not select exactly its expected records */
  static List<String> failures(List<OneRowCase> cases) throws CancelledTaskException, HyperDataException
  {
    List<String> failures = new ArrayList<>();

    for (OneRowCase oneRowCase : cases)
    {
      Set<HDT_Record> actual = run(List.of(oneRowCase.row), null, false);

      if (actual.equals(oneRowCase.expected) == false)
        failures.add(oneRowCase.description + ": expected " + names(oneRowCase.expected) + ", got " + names(actual));
    }

    return failures;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

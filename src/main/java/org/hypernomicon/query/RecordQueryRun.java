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

import static org.hypernomicon.util.Util.*;

import java.text.ParseException;
import java.util.*;
import java.util.function.Consumer;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.records.HDT_Record;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.query.sources.*;
import org.hypernomicon.util.boolEvaluator.BoolEvaluator;
import org.hypernomicon.util.boolEvaluator.BoolExpression;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.wrappers.HyperTableRow;

import javafx.concurrent.Worker.State;

//---------------------------------------------------------------------------

/**
 * One run of a query tab's record query rows, apart from the user interface: which records the run visits,
 * and which of them the rows select. Every row's query is initialized first, in row order; then each record
 * is evaluated against every row whose source holds it, and the rows' answers are combined with And, Or or
 * a custom expression over row numbers. Each row needs its own query instance (see
 * {@link QueryRegistry#newInstance(int) newInstance}), because a query keeps what {@link Query#init init}
 * prepares from its row's operands.
 */
public final class RecordQueryRun
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row of the run.
   * @param rowNumber The row's number in the query tab, by which a custom expression refers to it
   * @param tableRow The row passed to the query's evaluate function; it can be a row outside any table
   */
  public record RunRow(int rowNumber, HyperTableRow tableRow, QueryType queryType, Query<?> query, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) { }

  /** Called once for each record the run visits; it can cancel the run. */
  @FunctionalInterface
  public interface RecordVisitHandler { void recordVisited() throws CancelledTaskException; }

//---------------------------------------------------------------------------

  private final List<RunRow> rows;
  private final List<QuerySource> sources;  // One for each row, in the same order
  private final QuerySource combinedSource;

//---------------------------------------------------------------------------

  /**
   * Builds each row's source, which runs the filter of a filtered query, and the source combining them.
   */
  public RecordQueryRun(List<RunRow> rows)
  {
    this.rows = List.copyOf(rows);

    sources = this.rows.stream().map(row -> row.query.getSource(row.queryType, row.op1, row.op2, row.op3)).toList();
    combinedSource = combineSources(sources);
  }

//---------------------------------------------------------------------------

  public QuerySource combinedSource() { return combinedSource; }

  /** Lets each row's query undo what its init function did. Called once the run has ended, however it ended. */
  public void cleanup(State state)    { rows.forEach(row -> row.query.cleanup(state)); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Initializes every row's query, then evaluates each record of the combined source against every row
   * and passes each record the rows select to {@code recordSelected}.
   * @param customLogic The custom expression combining the rows' answers by row number, or null to combine them with And or Or
   * @param orLogic Whether to combine the rows' answers with Or rather than And when there is no custom expression
   * @param visitHandler Called for each record visited, before it is evaluated
   * @param recordSelected Called for each record the rows select
   * @throws CancelledTaskException if the visit handler cancels the run
   * @throws HyperDataException if a query fails, or the custom expression cannot be evaluated
   */
  public void evaluate(BoolExpression customLogic, boolean orLogic, RecordVisitHandler visitHandler, Consumer<HDT_Record> recordSelected) throws CancelledTaskException, HyperDataException
  {
    for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
    {
      RunRow row = rows.get(rowNdx);

      row.query.init(sources.get(rowNdx), row.op1, row.op2, row.op3);
    }

    Map<Integer, Boolean> results = new HashMap<>(rows.size());

    try
    {
      for (HDT_Record record : combinedSource)
      {
        visitHandler.recordVisited();

        boolean add = false;

        for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
        {
          RunRow row = rows.get(rowNdx);

          @SuppressWarnings("unchecked")
          boolean result = sources.get(rowNdx).contains(record) && ((Query<HDT_Record>)row.query).evaluate(record, row.tableRow, row.op1, row.op2, row.op3);

          if (customLogic != null) results.put(row.rowNumber, result);
          else if (rowNdx == 0)    add = result;
          else if (orLogic)        add = add || result;
          else                     add = add && result;
        }

        if ((customLogic == null) ? add : BoolEvaluator.evaluate(customLogic, results))
          recordSelected.accept(record);
      }
    }
    catch (ParseException e)
    {
      throw new HyperDataException("Error while evaluating custom logic expression: " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns the source of the records the run visits. If any of the rows' sources is unfiltered, the run
   * treats them all as unfiltered, visiting every record of their types; otherwise it visits the records
   * of the filtered sources.
   */
  private static QuerySource combineSources(List<QuerySource> sources)
  {
    // Collect the sources' record types, and whether any source is filtered or unfiltered

    boolean hasFiltered = false, hasUnfiltered = false;
    EnumSet<RecordType> unfilteredTypes = EnumSet.noneOf(RecordType.class);

    for (QuerySource source : sources)
    {
      unfilteredTypes.add(source.recordType());

      switch (source.sourceType())
      {
        case QST_filteredRecords :

          hasFiltered   = true; break;

        case QST_recordsByType : case QST_allRecords :

          hasUnfiltered = true; break;

        default : break;
      }
    }

    // Generate combined record source

    if (hasUnfiltered)
      return new CombinedUnfilteredQuerySource(unfilteredTypes);

    if (hasFiltered)
      return new CombinedFilteredQuerySource(sources);

    return new CombinedUnfilteredQuerySource(EnumSet.noneOf(RecordType.class));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

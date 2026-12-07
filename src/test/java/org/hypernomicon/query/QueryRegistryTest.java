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

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;

import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.records.HDT_Position;
import org.hypernomicon.query.Query.RecordQuery;
import org.hypernomicon.query.sources.DatasetQuerySource;
import org.hypernomicon.query.sources.QuerySource;
import org.hypernomicon.view.cellValues.GenericNonRecordHTC;
import org.hypernomicon.view.cellValues.HyperTableCell;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.Test;

//---------------------------------------------------------------------------

/**
 * Query favorites find a row's query by its ID in the registry, so each ID must belong to one query.
 * Each row of a query tab evaluates with its own instance of its query, so that two rows can use the
 * same query with different operands.
 */
class QueryRegistryTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  @Test
  void eachQueryIDBelongsToOneQuery()
  {
    List<Integer> ids = QueryRegistry.all().stream().map(Query::getID).toList();
    Set<Integer> seen = new HashSet<>();

    assertFalse(ids.isEmpty());
    assertEquals(List.of(), ids.stream().filter(id -> seen.add(id) == false).toList(), "IDs used by more than one query");
  }

//---------------------------------------------------------------------------

  @Test
  void eachQueryIsFoundByItsID()
  {
    QueryRegistry.all().forEach(query -> assertSame(query, QueryRegistry.withID(query.getID())));

    assertNull(QueryRegistry.withID(-1));
  }

//---------------------------------------------------------------------------

  @Test
  void eachNewInstanceIsAQueryOfItsOwn()
  {
    QueryRegistry.all().forEach(query ->
    {
      Query<?> first  = QueryRegistry.newInstance(query.getID()),
               second = QueryRegistry.newInstance(query.getID());

      assertNotNull(first, "No new instance of query " + query.getID());
      assertNotSame(query, first, "The new instance of query " + query.getID() + " is the one the registry lists");
      assertNotSame(first, second, "Two new instances of query " + query.getID() + " are the same object");
      assertSame(query.getClass(), first.getClass());
      assertEquals(query.getDescription(), first.getDescription());
    });

    assertNull(QueryRegistry.newInstance(-1));
  }

//---------------------------------------------------------------------------

  /**
   * Two rows of one query tab, both "with name containing" but with different text, must each match by
   * their own text. A query keeps its text in a field set by init, so rows sharing one instance would
   * both match by the text of the row initialized last.
   */
  @Test
  void rowsUsingTheSameQueryEachMatchByTheirOwnOperand() throws HyperDataException
  {
    HDT_Position position = TestHyperDB.instance().createNewBlankRecord(hdtPosition);
    position.setName("Alpha position");

    RecordQuery firstRow  = (RecordQuery) QueryRegistry.newInstance(GeneralQueries.QUERY_WITH_NAME_CONTAINING),
                secondRow = (RecordQuery) QueryRegistry.newInstance(GeneralQueries.QUERY_WITH_NAME_CONTAINING);

    HyperTableCell firstText  = new GenericNonRecordHTC("alpha", hdtNone),
                   secondText = new GenericNonRecordHTC("beta" , hdtNone),
                   blank      = GenericNonRecordHTC.blankCell;

    // As in a run of the query tab: every row's init, then every row's evaluate for each record

    QuerySource positions = new DatasetQuerySource(hdtPosition);

    firstRow .init(positions, firstText , blank, blank);
    secondRow.init(positions, secondText, blank, blank);

    assertTrue (firstRow .evaluate(position, null, firstText , blank, blank), "The row searching for \"alpha\" should match");
    assertFalse(secondRow.evaluate(position, null, secondText, blank, blank), "The row searching for \"beta\" should not match");
  }

//---------------------------------------------------------------------------

}

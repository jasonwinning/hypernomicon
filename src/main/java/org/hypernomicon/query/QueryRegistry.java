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

import java.util.*;
import java.util.function.Supplier;

//---------------------------------------------------------------------------

/**
 * The record queries, each registered as a factory. One instance of each query, made when the registry
 * is first used, describes it: a query tab lists the queries by it, and a query favorite looks up the
 * query each of its rows was saved with, to ask which operands hold records. Each row of a query tab
 * evaluates with its own instance from {@link #newInstance(int) newInstance}, because a query keeps what
 * {@link Query#init init} prepares from the row's operands for its {@link Query#evaluate evaluate} calls.
 */
public final class QueryRegistry
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private QueryRegistry() { throw new UnsupportedOperationException("Instantiation is not allowed."); }

  private static final List<Query<?>> queries;
  private static final Map<Integer, Supplier<Query<?>>> idToFactory;

//---------------------------------------------------------------------------

  public static List<Query<?>> all() { return queries; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static
  {
    List<Supplier<Query<?>>> factories = new ArrayList<>();

    GeneralQueries .addQueries(factories);
    FolderQueries  .addQueries(factories);
    PersonQueries  .addQueries(factories);
    ArgumentQueries.addQueries(factories);
    WorkQueries    .addQueries(factories);

    List<Query<?>> list = new ArrayList<>();
    Map<Integer, Supplier<Query<?>>> map = new HashMap<>();

    factories.forEach(factory ->
    {
      Query<?> query = factory.get();

      list.add(query);
      map.putIfAbsent(query.getID(), factory);
    });

    queries = List.copyOf(list);
    idToFactory = Map.copyOf(map);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns the instance that describes the query with the given ID, or null if there is none: the ID
   * can be a report's, or that of a query that is only available while debugging.
   */
  public static Query<?> withID(int queryID)
  {
    return queries.stream().filter(query -> query.getID() == queryID).findFirst().orElse(null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a new instance of the query with the given ID, or null if there is none. Rows that each
   * have their own instance can use the same query with different operands.
   */
  public static Query<?> newInstance(int queryID)
  {
    return nullSwitch(idToFactory.get(queryID), null, Supplier::get);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

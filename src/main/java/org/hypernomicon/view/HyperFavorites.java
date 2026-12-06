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

package org.hypernomicon.view;

import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.HDT_Record;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.query.QueryRegistry;
import org.hypernomicon.view.cellValues.*;

import static org.hypernomicon.App.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.view.cellValues.HyperTableCell.*;

import java.util.ArrayList;
import java.util.List;
import java.util.prefs.BackingStoreException;
import java.util.prefs.Preferences;
import java.util.stream.Stream;

import javafx.scene.control.Menu;
import javafx.scene.control.MenuItem;

//---------------------------------------------------------------------------

public class HyperFavorites
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static class RecordFavorite extends MenuItem
  {
    public RecordFavorite(HDT_Record record)
    {
      super(getRecordText(record));
      this.record = record;
      setOnAction(event -> ui.goToRecord(record, true));
    }

  //---------------------------------------------------------------------------

    private final HDT_Record record;

  //---------------------------------------------------------------------------

    private static String getRecordText(HDT_Record record)
    {
      return getTypeName(record.getType()) + ": " + record.defaultChoiceText();
    }

  //---------------------------------------------------------------------------

    private void update()
    {
      setText(getRecordText(record));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static class QueryFavorite extends MenuItem
  {
    public QueryFavorite(String name, boolean autoexec, String customLogic, boolean orLogic)
    {
      super("Query: " + name);

      this.name = name;
      this.autoexec = autoexec;
      this.customLogic = customLogic;
      this.orLogic = orLogic;

      // Lambda uses this.name and this.autoexec (not the constructor parameters)
      // so later edits via rename() or direct autoexec mutation take effect for
      // future invocations of this menu item.

      setOnAction(event -> ui.showSearch(this.autoexec, null, -1, this, null, null, this.name));
    }

  //---------------------------------------------------------------------------

    public final List<QueryRow> rows = new ArrayList<>();
    public final String customLogic;
    public final boolean orLogic;

    public String name;
    public boolean autoexec;

  //---------------------------------------------------------------------------

    /** Update the favorite's name and the menu item text in sync. */
    public void rename(String newName)
    {
      this.name = newName;
      setText("Query: " + newName);
    }

  //---------------------------------------------------------------------------

    public void removeFromList(List<MenuItem> items)
    {
      nullSwitch(items.stream().map(item -> (QueryFavorite)item).filter(this::equals).findFirst().orElse(null),
                 items::remove);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static class QueryRow
  {
    public final HyperTableCell[] cells = new HyperTableCell[QUERY_FAV_ROW_COLUMN_COUNT];

    /**
     * Puts a cell holding only the given ID, text and record type in the given column, tied to no query
     * tab's row and to no query instance. The query type and query get cells that name no record, since
     * their IDs are not record IDs; an operand's ID and record type can name a record.
     */
    public void setCell(int colNdx, int id, String text, RecordType type)
    {
      cells[colNdx] = colNdx < FIRST_OPERAND_COL_NDX ? new GenericNonRecordHTC(id, text, type) : new RecordHTC(id, text, type);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final List<MenuItem> recordFavList, queryFavList;

  // A query favorite's row holds the query table's cells from the query type column on

  private static final int QUERY_FAV_ROW_COLUMN_COUNT = 5,
                           QUERY_COL_NDX              = 1,
                           FIRST_OPERAND_COL_NDX      = 2;

  public static final int FIRST_FAV_MENU_ITEM_NDX = 4;

  HyperFavorites(Menu mnuFavorites, Menu mnuQueries)
  {
    recordFavList = mnuFavorites.getItems();
    queryFavList  = mnuQueries  .getItems();
  }

//---------------------------------------------------------------------------

  private Stream<QueryRow> queryFavRows()                     { return queryFavList.stream().flatMap(menuItem -> ((QueryFavorite)menuItem).rows.stream()); }
  private static HyperTableCell emptyOperand(RecordType type) { return new RecordHTC(-1, "", type); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void saveToPrefNode() throws BackingStoreException
  {
    Preferences node = db.prefs.node("favorites");

    node.node("recordIDs").clear();
    node.node("recordTypes").clear();
    node.node("favTypes").clear();
    node.node("queries").removeNode();

    int mainCount = recordFavList.size() - FIRST_FAV_MENU_ITEM_NDX;

    node.putInt("count", mainCount + queryFavList.size());

    for (int favNdx = 0; favNdx < mainCount; favNdx++)
    {
      RecordFavorite favItem = (RecordFavorite) recordFavList.get(favNdx + FIRST_FAV_MENU_ITEM_NDX);

      node.node("favTypes").put(String.valueOf(favNdx), "record");

      node.node("ids").putInt(String.valueOf(favNdx), favItem.record.getID());
      node.node("types").put(String.valueOf(favNdx), Tag.getTypeTagStr(favItem.record.getType()));
    }

    for (int queryNdx = 0; queryNdx < queryFavList.size(); queryNdx++)
    {
      QueryFavorite favItem = (QueryFavorite) queryFavList.get(queryNdx);

      int favNdx = mainCount + queryNdx;

      node.node("favTypes").put(String.valueOf(favNdx), "query");

      node.node("queries").node("query" + favNdx).put       ("name"       , favItem.name       );
      node.node("queries").node("query" + favNdx).put       ("customLogic", favItem.customLogic);
      node.node("queries").node("query" + favNdx).putInt    ("rowCount"   , favItem.rows.size());
      node.node("queries").node("query" + favNdx).putBoolean("autoexec"   , favItem.autoexec   );
      node.node("queries").node("query" + favNdx).putBoolean("orLogic"    , favItem.orLogic    );

      for (int rowNdx = 0; rowNdx < favItem.rows.size(); rowNdx++)
      {
        for (int colNdx = 0; colNdx < QUERY_FAV_ROW_COLUMN_COUNT; colNdx++)
        {
          HyperTableCell cell = favItem.rows.get(rowNdx).cells[colNdx];
          RecordType type = getCellType(cell);
          String typeStr = type == hdtNone ? "all" : Tag.getTypeTagStr(type);

          node.node("queries").node("query" + favNdx).node("row" + rowNdx).node("col" + colNdx).putInt("id"  , getCellID  (cell));
          node.node("queries").node("query" + favNdx).node("row" + rowNdx).node("col" + colNdx).put   ("text", getCellText(cell));
          node.node("queries").node("query" + favNdx).node("row" + rowNdx).node("col" + colNdx).put   ("type", typeStr          );
        }
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void loadFromPrefNode()
  {
    clear();

    boolean showedMessage = false;

    Preferences node = db.prefs.node("favorites");

    for (int count = node.getInt("count", 0), ndx = 0; ndx < count; ndx++)
    {
      if ("record".equals(node.node("favTypes").get(String.valueOf(ndx), "")))
      {
        int id = node.node("ids").getInt(String.valueOf(ndx), -1);
        RecordType type = Tag.parseTypeTagStr(node.node("types").get(String.valueOf(ndx), ""));

        nullSwitch((HDT_Record)db.records(type).getByID(id), record -> recordFavList.add(new RecordFavorite(record)));
      }
      else if ("query".equals(node.node("favTypes").get(String.valueOf(ndx), "")))
      {
        String  name        = node.node("queries").node("query" + ndx).get       ("name"       , "query" + ndx),
                customLogic = node.node("queries").node("query" + ndx).get       ("customLogic", ""           );
        boolean autoexec    = node.node("queries").node("query" + ndx).getBoolean("autoexec"   , false        ),
                orLogic     = node.node("queries").node("query" + ndx).getBoolean("orLogic"    , false        );
        int     rowCount    = node.node("queries").node("query" + ndx).getInt    ("rowCount"   , 0            );

        QueryFavorite query = new QueryFavorite(name, autoexec, customLogic, orLogic);

        for (int rowNdx = 0; rowNdx < rowCount; rowNdx++)
        {
          QueryRow row = new QueryRow();

          // This try block is for backwards compatibility (displaying a warning message at least) with v1.24.2
          try
          {
            if ((rowCount > 1) && (showedMessage == false) && node.node("queries").node("query" + ndx).node("row" + rowNdx).nodeExists("col" + QUERY_FAV_ROW_COLUMN_COUNT))
            {
              warningPopup("You may need to review the logic settings for one or more query favorites. The logic settings may not have loaded properly because they were saved in an older format.");
              showedMessage = true;
            }
          }
          catch (BackingStoreException e) { noOp(); }

          for (int colNdx = 0; colNdx < QUERY_FAV_ROW_COLUMN_COUNT; colNdx++)
          {
            int id         = node.node("queries").node("query" + ndx).node("row" + rowNdx).node("col" + colNdx).getInt("id", -1);
            String text    = node.node("queries").node("query" + ndx).node("row" + rowNdx).node("col" + colNdx).get("text", ""),
                   typeStr = node.node("queries").node("query" + ndx).node("row" + rowNdx).node("col" + colNdx).get("type", "all");

            row.setCell(colNdx, id, text, "all".equals(typeStr) ? hdtNone : Tag.parseTypeTagStr(typeStr));
          }

          emptyOperandsNamingMissingRecords(row);

          query.rows.add(row);
        }

        queryFavList.add(query);
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void clear()
  {
    while (recordFavList.size() > FIRST_FAV_MENU_ITEM_NDX)
      recordFavList.remove(FIRST_FAV_MENU_ITEM_NDX);

    queryFavList.clear();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  int indexOfRecord(HDT_Record record)
  {
    if (record != null)
    {
      for (int ndx = FIRST_FAV_MENU_ITEM_NDX; ndx < recordFavList.size(); ndx++)
      {
        RecordFavorite item = (RecordFavorite) recordFavList.get(ndx);

        if (item.record == record)
          return ndx;
      }
    }

    return -1;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean queryFavNameExists(String str)
  {
    return queryFavList.stream().map(menuItem -> (QueryFavorite)menuItem)
                                .anyMatch(fav -> fav.name.equals(str));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void changeRecordID(RecordType changedType, int oldID, int newID)
  {
    queryFavRows().forEach(row ->
    {
      for (int colNdx = FIRST_OPERAND_COL_NDX; colNdx < QUERY_FAV_ROW_COLUMN_COUNT; colNdx++)
        if (namesRecord(row, colNdx, changedType, oldID))
          row.cells[colNdx] = row.cells[colNdx].getCopyWithID(newID);
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Empties each query favorite operand that names the record, so that a record created later with
   * the same ID does not take its place.
   */
  void removeRecordFromQueries(HDT_Record record)
  {
    queryFavRows().forEach(row ->
    {
      for (int colNdx = FIRST_OPERAND_COL_NDX; colNdx < QUERY_FAV_ROW_COLUMN_COUNT; colNdx++)
        if (namesRecord(row, colNdx, record.getType(), record.getID()))
          row.cells[colNdx] = emptyOperand(record.getType());
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Empties each operand of the row that names a record that does not exist, as one deleted before
   * deletions emptied the operands that named the record.
   */
  private static void emptyOperandsNamingMissingRecords(QueryRow row)
  {
    for (int colNdx = FIRST_OPERAND_COL_NDX; colNdx < QUERY_FAV_ROW_COLUMN_COUNT; colNdx++)
    {
      RecordType type = getCellType(row.cells[colNdx]);
      int id = getCellID(row.cells[colNdx]);

      if (allRealRecordTypes().contains(type) && namesRecord(row, colNdx, type, id) && (db.records(type).getByID(id) == null))
        row.cells[colNdx] = emptyOperand(type);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the cell in the given column of a query favorite's row names the record with the given type
   * and ID. Only the operands that the row's query says can hold a record can name one: in the others,
   * a cell can carry the same type and number without naming a record.
   */
  private static boolean namesRecord(QueryRow row, int colNdx, RecordType type, int id)
  {
    HyperTableCell cell = row.cells[colNdx];

    return (colNdx >= FIRST_OPERAND_COL_NDX) && (id > 0) && (getCellID(cell) == id) && (getCellType(cell) == type) &&
           nullSwitch(QueryRegistry.withID(getCellID(row.cells[QUERY_COL_NDX])), false,
                      query -> query.isRecordOperand(colNdx - FIRST_OPERAND_COL_NDX + 1));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void updateItems()
  {
    for (int ndx = FIRST_FAV_MENU_ITEM_NDX; ndx < recordFavList.size(); ndx++)
      ((RecordFavorite) recordFavList.get(ndx)).update();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

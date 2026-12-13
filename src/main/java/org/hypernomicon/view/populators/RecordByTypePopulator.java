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

import java.util.*;
import java.util.function.Function;
import java.util.function.Predicate;

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.view.populators.Populator.CellValueType.*;

import org.hypernomicon.model.records.HDT_Record;
import org.hypernomicon.model.records.RecordType;
import org.hypernomicon.view.cellValues.GenericNonRecordHTC;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.wrappers.HyperTableRow;

//---------------------------------------------------------------------------

public class RecordByTypePopulator extends RecordPopulator
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final Map<HyperTableRow, RecordType> rowToRecordType = new HashMap<>();
  private final Map<HyperTableRow, Boolean> rowToChanged = new HashMap<>();
  private final Map<HyperTableRow, List<HyperTableCell>> rowToChoices = new HashMap<>();

//---------------------------------------------------------------------------

  public RecordByTypePopulator()
  {
    super(null, DisplayKind.defaultChoiceText);
  }

  public RecordByTypePopulator(Predicate<Integer> idFilter, Function<HDT_Record, String> textFunction)
  {
    super(idFilter, textFunction);
  }

  public RecordByTypePopulator(Predicate<Integer> idFilter, DisplayKind displayKind)
  {
    super(idFilter, displayKind);
  }

//---------------------------------------------------------------------------

  @Override public CellValueType getValueType() { return cvtRecord; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public final void setRecordType(RecordType newType)
  {
    setRecordType(dummyRow, newType);
  }

  public void setRecordType(HyperTableRow row, RecordType newType)
  {
    if (rowToRecordType.put(row, newType) != newType)
      rowToChanged.put(row, true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public List<HyperTableCell> populate(HyperTableRow row, boolean force)
  {
    rowToRecordType.putIfAbsent(row, hdtNone);

    List<HyperTableCell> choices = rowToChoices.computeIfAbsent(row, _ -> new ArrayList<>());

    if ((hasChanged(row) == false) && (force == false))
      return choices;

    RecordType recordType = rowToRecordType.get(row);

    // Choices of the record type that are not records were added with addEntry, as an author who is only a name is.
    // The database has no record to list them from again, so they are carried over the rebuild.

    List<HyperTableCell> addedChoices = choices.stream().filter(choice -> (HyperTableCell.getCellID(choice) < 1) && (HyperTableCell.getCellType(choice) == recordType)).toList();

    choices.clear();

    if ((recordType == hdtNone) || db.isOffline())
    {
      choices.add(GenericNonRecordHTC.blankCell);
      return choices;
    }

    populateRecordCells(choices, db.records(recordType).keyIterable(), recordType);

    addedChoices.forEach(choice -> addEntryToList(choices, choice));

    rowToChanged.put(row, false);
    return choices;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public HyperTableCell match(HyperTableRow row, HyperTableCell cell)
  {
    return hasChanged(row) ?
      match(row, HyperTableCell.getCellID(cell), HyperTableCell.getCellType(cell), false)
    :
      matchFromList(row, cell);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public HyperTableCell getChoiceByID(HyperTableRow row, int id)
  {
    return hasChanged(row) ?
      match(row, id, hdtNone, true)
    :
      super.getChoiceByID(row, id);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private HyperTableCell match(HyperTableRow row, int id, RecordType recordType, boolean ignoreRecordType)
  {
    RecordType rowRecordType = rowToRecordType.computeIfAbsent(row, _ -> hdtNone);

    return ((rowRecordType == hdtNone) ||
            (id < 1) ||
            ((ignoreRecordType == false) && (rowRecordType != recordType))) ?
      GenericNonRecordHTC.blankCell
    :
      generateCell(db.records(rowRecordType).getByID(id));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected boolean hasChanged(HyperTableRow row)
  {
    return rowToChanged.computeIfAbsent(row, _ -> true);

  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void setChanged(HyperTableRow row)
  {
    rowToChanged.put(row, true);
  }
//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public RecordType getRecordType(HyperTableRow row)
  {
    return rowToRecordType.getOrDefault(row, hdtNone);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void clear()
  {
    rowToChanged   .clear();
    rowToChoices   .clear();
    rowToRecordType.clear();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public HyperTableCell addEntry(HyperTableRow row, int id, String text)
  {
    RecordType type = ((id > 0) || strNotNullOrEmpty(text)) ? rowToRecordType.getOrDefault(row, hdtNone) : hdtNone;

    return createAndAddCell(row, rowToChoices, id, text, type);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public HyperTableCell addEntry(HyperTableRow row, HyperTableCell cell)
  {
    return addEntryToList(rowToChoices.computeIfAbsent(row, _ -> new ArrayList<>()), cell);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

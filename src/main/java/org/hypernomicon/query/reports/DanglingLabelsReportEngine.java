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

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.Util.*;

import java.util.*;

import org.hypernomicon.HyperTask;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.unities.HDT_Hub;
import org.hypernomicon.model.unities.HDT_RecordWithMainText;
import org.hypernomicon.view.cellValues.*;
import org.hypernomicon.view.wrappers.HyperTable;
import org.hypernomicon.view.wrappers.HyperTableRow;

import javafx.collections.FXCollections;
import javafx.scene.control.TableView;

//---------------------------------------------------------------------------

public class DanglingLabelsReportEngine extends ReportEngine
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private record LabelPair(HDT_WorkLabel parent, HDT_WorkLabel child) { }

  /** For each pair of labels found, the parent and child records united with them, described as the second column shows them */
  private final Map<LabelPair, List<String>> pairToUnitedRecords = new LinkedHashMap<>();
  private final List<HyperTableRow> rows = new ArrayList<>();
  private HyperTable ht;

//---------------------------------------------------------------------------

  @Override public List<HyperTableRow> getRows()     { return rows; }

  private static String typeAndName(HDT_Record record) { return getTypeName(record.getType()).toLowerCase() + ": \"" + record.name() + '"'; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void generate(HyperTask task, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
  {
    rows.clear();
    pairToUnitedRecords.clear();

    if (db.isOffline()) return;

    for (HDT_WorkLabel childLabel : db.workLabels)
    {
      if (childLabel.hasHub() == false)
        continue;

      HDT_Hub childHub = childLabel.getHub();

      nullSwitch(childHub.getDebate(), childDebate ->
      {
        addMatches(childDebate, childDebate.largerDebates  , childLabel);
        addMatches(childDebate, childDebate.largerPositions, childLabel);
      });

      nullSwitch(childHub.getPosition(), childPos ->
      {
        addMatches(childPos, childPos.largerDebates  , childLabel);
        addMatches(childPos, childPos.largerPositions, childLabel);
      });

      nullSwitch(childHub.getNote   (), childNote    -> addMatches(childNote   , childNote   .parentNotes   , childLabel));
      nullSwitch(childHub.getConcept(), childConcept -> addMatches(childConcept, childConcept.parentConcepts, childLabel));
    }

    pairToUnitedRecords.forEach((pair, unitedRecords) ->
    {
      HyperTableCell labelsCell  = new RecordHTC(pair.parent, "Parent: \"" + pair.parent.name() + "\" Child: \"" + pair.child.name() + '"'),
                     recordsCell = new GenericNonRecordHTC(String.join("; ", unitedRecords), hdtNone);

      rows.add(new HyperTableRow(FXCollections.observableArrayList(labelsCell, recordsCell), ht));
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Records a match for each of the child record's parents whose label does not have the child label
   * anywhere under it, naming the parent and child records. A pair of labels found through more than one
   * pair of records gets one row, naming each pair of records.
   */
  private void addMatches(HDT_RecordWithMainText child, List<? extends HDT_RecordWithMainText> parents, HDT_WorkLabel childLabel)
  {
    for (HDT_RecordWithMainText parent : parents)
    {
      HDT_WorkLabel parentLabel = nullSwitch(parent.getHub(), null, HDT_Hub::getLabel);

      if ((parentLabel != null) && (childLabel.isUnder(parentLabel) == false))
        pairToUnitedRecords.computeIfAbsent(new LabelPair(parentLabel, childLabel), _ -> new ArrayList<>())
                           .add("Parent " + typeAndName(parent) + " Child " + typeAndName(child));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override HyperTable prepTable(TableView<HyperTableRow> tv)
  {
    this.tv = tv;

    addCol("Parent and child label", 600);
    addCol("United records"        , 600);

    ht = new HyperTable(tv, 0, false, "");

    ht.addLabelCol(hdtWorkLabel);
    ht.addLabelCol(hdtNone);

    return ht;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

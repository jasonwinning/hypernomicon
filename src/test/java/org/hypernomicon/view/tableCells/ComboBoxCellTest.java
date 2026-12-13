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

package org.hypernomicon.view.tableCells;

import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.util.FxTestUtil;
import org.hypernomicon.view.cellValues.*;

//---------------------------------------------------------------------------

/**
 * Which value a combo box cell stores when its editor commits one. The editor finds its value by
 * text, so for a cell that shows the same text as another choice, it can commit that other choice.
 */
class ComboBoxCellTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final HyperTableCell cell = new PersonNameHTC(new PersonName("", "Alpha, Bravo"));

//---------------------------------------------------------------------------

  @BeforeAll
  static void initJfx()
  {
    FxTestUtil.initJfx();
  }

//---------------------------------------------------------------------------

  /**
   * A cell keeps its own value when the editor commits another choice that shows the same text for no
   * record, or that text as it was typed.
   */
  @Test
  void valueShowingTheCellsOwnTextIsTheCellsOwnValue()
  {
    HyperTableCell otherChoice = new PersonNameHTC(new PersonName("Bravo", "Alpha")),
                   typedText   = new GenericNonRecordHTC("Alpha, Bravo", hdtPerson);

    assertNotEquals(cell, otherChoice, "The two choices should differ although they show the same text");

    assertSame(cell, ComboBoxCell.valueToCommit(cell, otherChoice));
    assertSame(cell, ComboBoxCell.valueToCommit(cell, typedText));
  }

//---------------------------------------------------------------------------

  /**
   * A value for a record, although it shows the cell's own text, and a value that shows other text
   * are stored as they are.
   */
  @Test
  void valueForARecordOrShowingOtherTextIsStored()
  {
    HyperTableCell recordChoice = new RecordHTC(1, "Alpha, Bravo", hdtPerson),
                   otherText    = new PersonNameHTC(new PersonName("Charlie", "Delta"));

    assertSame(recordChoice, ComboBoxCell.valueToCommit(cell, recordChoice));
    assertSame(otherText   , ComboBoxCell.valueToCommit(cell, otherText));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

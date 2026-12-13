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

package org.hypernomicon.view.wrappers;

import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.view.populators.Populator.CellValueType.*;
import static org.hypernomicon.view.wrappers.HyperTableColumn.HyperCtrlType.*;

import static org.junit.jupiter.api.Assertions.*;

import javafx.scene.control.ComboBox;
import javafx.scene.control.skin.ComboBoxListViewSkin;
import javafx.scene.input.KeyCode;
import javafx.scene.input.KeyEvent;

import org.junit.jupiter.api.*;

import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.util.FxTestUtil;
import org.hypernomicon.view.cellValues.GenericNonRecordHTC;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.populators.Populator;

//---------------------------------------------------------------------------

/**
 * Which choice an editable combo box ends up with in the places where it finds one by the text its
 * editor shows. Two of the choices show the same text, and the second of them is the value: whatever
 * the combo box does while that text is unchanged, the value stays. The combo box has a skin, which
 * owns the popup list and reports a change of value, but no scene.
 */
class HyperCBTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final HyperTableCell earlierChoice = new GenericNonRecordHTC(1, "Smith, John", hdtNone),
                               valueChoice   = new GenericNonRecordHTC(2, "Smith, John", hdtNone),
                               otherChoice   = new GenericNonRecordHTC("Doe, Jane", hdtNone);

  private ComboBox<HyperTableCell> cb;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB.instance();  // Looking text up among the choices scans it for search keys
    FxTestUtil.initJfx();
  }

//---------------------------------------------------------------------------

  @BeforeEach
  void createComboBox()
  {
    FxTestUtil.runFxAndWait(() ->
    {
      cb = new ComboBox<>();

      HyperCB hcb = new HyperCB(cb, ctEditableLimitedDropDown, Populator.createWithFullMatching(cvtRecord, earlierChoice, valueChoice, otherChoice));

      cb.setSkin(new ComboBoxListViewSkin<>(cb));

      hcb.populate(false);
      hcb.select(valueChoice);

      assertEquals("Smith, John", cb.getEditor().getText(), "The editor should show the value's text");
    });
  }

//---------------------------------------------------------------------------

  /** Pressing Enter with the editor still showing the value keeps the value */
  @Test
  void enterKeepsValueTheEditorShows()
  {
    FxTestUtil.runFxAndWait(() ->
    {
      cb.fireEvent(new KeyEvent(KeyEvent.KEY_PRESSED, KeyEvent.CHAR_UNDEFINED, "", KeyCode.ENTER, false, false, false, false));

      assertSame(valueChoice, cb.getValue());
    });
  }

//---------------------------------------------------------------------------

  /** Scrolling the popup list to the editor's text selects the value's own row, and selecting a row makes its choice the value */
  @Test
  void scrollingToValueSelectsItsOwnRow()
  {
    FxTestUtil.runFxAndWait(() ->
    {
      assertTrue(AutoCompleteCBHelper.scrollToValue(cb));

      assertSame(valueChoice, cb.getValue());
    });
  }

//---------------------------------------------------------------------------

  /** Making the editor's text the value again, as the combo box does when it loses the focus, keeps the value */
  @Test
  void committingEditorTextKeepsValueTheEditorShows()
  {
    FxTestUtil.runFxAndWait(() ->
    {
      cb.commitValue();

      assertSame(valueChoice, cb.getValue());
    });
  }

//---------------------------------------------------------------------------

  /**
   * Text typed into the editor is still looked up among the choices: when the combo box makes it the
   * value, the choice that shows the text in other letter case replaces it
   */
  @Test
  void typedTextIsLookedUpWhenCommitted()
  {
    FxTestUtil.runFxAndWait(() ->
    {
      cb.getEditor().setText("doe, jane");
      cb.getEditor().positionCaret(9);
      cb.fireEvent(new KeyEvent(KeyEvent.KEY_RELEASED, KeyEvent.CHAR_UNDEFINED, "", KeyCode.E, false, false, false, false));

      cb.commitValue();

      assertSame(otherChoice, cb.getValue());
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

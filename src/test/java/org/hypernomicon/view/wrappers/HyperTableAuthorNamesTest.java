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

import static org.junit.jupiter.api.Assertions.*;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import javafx.scene.control.TableColumn;
import javafx.scene.control.TableView;

import org.junit.jupiter.api.*;

import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.model.relations.ObjectGroup;
import org.hypernomicon.util.FxTestUtil;
import org.hypernomicon.view.cellValues.PersonNameHTC;

//---------------------------------------------------------------------------

/**
 * An author table gives back the names its rows were loaded with, as they are: each row's cell holds
 * its name. Only text put into a row in a cell of another kind is read as a typed name. The table is
 * laid out like the Work tab's without its first column: author, editor, translator.
 */
class HyperTableAuthorNamesTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final int AUTHOR_COL_NDX = 0,
                           EDITOR_COL_NDX = 1,
                           TRANS_COL_NDX  = 2;

  private static TestHyperDB db;

  private HDT_Work work;
  private HyperTable table;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
    FxTestUtil.initJfx();
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    db.closeAndOpen();  // Leave no records behind for other test classes
  }

//---------------------------------------------------------------------------

  @BeforeEach
  void createTable()
  {
    work = db.createNewBlankRecord(hdtWork);

    FxTestUtil.runFxAndWait(() ->
    {
      TableView<HyperTableRow> tv = new TableView<>();

      for (int ndx = 0; ndx < 3; ndx++)
        tv.getColumns().add(new TableColumn<>());

      table = new HyperTable(tv, AUTHOR_COL_NDX, true, null);

      table.addAuthorEditCol(() -> work, null);
      table.addCheckboxCol();
      table.addCheckboxCol();
    });
  }

//---------------------------------------------------------------------------

  private List<ObjectGroup> authorGroups()
  {
    AtomicReference<List<ObjectGroup>> groups = new AtomicReference<>();

    FxTestUtil.runFxAndWait(() -> groups.set(table.getAuthorGroups(work, AUTHOR_COL_NDX, -1, EDITOR_COL_NDX, TRANS_COL_NDX)));

    return groups.get();
  }

//---------------------------------------------------------------------------

  private static void assertParts(String expectedFirst, String expectedLast, PersonName name)
  {
    assertEquals(expectedFirst, name.getFirst(), "First name");
    assertEquals(expectedLast , name.getLast (), "Last name" );
  }

//---------------------------------------------------------------------------

  private List<HyperTableRow> buildNameRows(List<PersonName> names)
  {
    List<HyperTableRow> rows = new ArrayList<>();

    FxTestUtil.runFxAndWait(() -> table.buildRows(names, (row, name) ->
    {
      table.setAuthorNameCell(row, AUTHOR_COL_NDX, name);
      rows.add(row);
    }));

    return rows;
  }

//---------------------------------------------------------------------------

  /**
   * A row gives back the name it was loaded with, as it is, where reading its text as a typed name
   * would divide or recase it; once the row's cell is replaced by one of other text, that text is read
   * as a typed name.
   */
  @Test
  void rowGivesBackItsLoadedNameUntilItsTextChanges()
  {
    List<HyperTableRow> rows = buildNameRows(List.of(new PersonName("", "Alpha Bravo Institute"), new PersonName("ALPHA", "BRAVO")));

    List<ObjectGroup> groups = authorGroups();

    assertEquals(2, groups.size());
    assertParts(""     , "Alpha Bravo Institute", groups.get(0).getPrimaryName());
    assertParts("ALPHA", "BRAVO"                , groups.get(1).getPrimaryName());

    assertParts("", "Alpha Bravo Institute", PersonNameHTC.nameOf(rows.get(0).getCell(AUTHOR_COL_NDX)));

    FxTestUtil.runFxAndWait(() -> rows.get(0).setCellValue(AUTHOR_COL_NDX, table.getPopulator(AUTHOR_COL_NDX).addEntry(rows.get(0), "Charlie Delta")));

    assertParts("Charlie", "Delta", authorGroups().getFirst().getPrimaryName());
    assertParts("Charlie", "Delta", PersonNameHTC.nameOf(rows.get(0).getCell(AUTHOR_COL_NDX)));
  }

//---------------------------------------------------------------------------

  /**
   * Two rows whose names differ as written but show the same text each give back their own name:
   * "Last, First" for a name with both parts, and a whole name with a comma in it.
   */
  @Test
  void rowsShowingTheSameTextGiveBackTheirOwnNames()
  {
    List<HyperTableRow> rows = buildNameRows(List.of(new PersonName("Bravo", "Alpha"), new PersonName("", "Alpha, Bravo")));

    assertEquals("Alpha, Bravo", rows.get(0).getText(AUTHOR_COL_NDX));
    assertEquals("Alpha, Bravo", rows.get(1).getText(AUTHOR_COL_NDX));

    List<ObjectGroup> groups = authorGroups();

    assertEquals(2, groups.size());
    assertParts("Bravo", "Alpha"       , groups.get(0).getPrimaryName());
    assertParts(""     , "Alpha, Bravo", groups.get(1).getPrimaryName());
  }

//---------------------------------------------------------------------------

  /**
   * Ticking Editor on one row of a work's authors and saving the table leaves the name in the other
   * row as it was, although the save rebuilds every author from the rows.
   */
  @Test
  void savingAfterAnotherRowChangesKeepsLoadedNames()
  {
    work.getAuthors().add(new RecordAuthor(work, new PersonName(""       , "Alpha Bravo Institute"), Roles.AUTHOR, Ternary.Unset));
    work.getAuthors().add(new RecordAuthor(work, new PersonName("Charlie", "Delta"                ), Roles.AUTHOR, Ternary.Unset));

    List<HyperTableRow> rows = new ArrayList<>();

    FxTestUtil.runFxAndWait(() ->
    {
      table.buildRows(work.getAuthors(), (row, author) ->
      {
        table.setAuthorNameCell(row, AUTHOR_COL_NDX, author.getName());
        row.setCheckboxValue(EDITOR_COL_NDX, author.getIsEditor());
        row.setCheckboxValue(TRANS_COL_NDX , author.getIsTrans ());
        rows.add(row);
      });

      rows.get(1).setCheckboxValue(EDITOR_COL_NDX, true);
    });

    work.setAuthors(authorGroups());

    List<RecordAuthor> authors = work.getAuthors().stream().toList();

    assertEquals(Roles.EDITOR, authors.get(1).getRoles(), "The changed row should have been saved");
    assertParts("", "Alpha Bravo Institute", authors.get(0).getName());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

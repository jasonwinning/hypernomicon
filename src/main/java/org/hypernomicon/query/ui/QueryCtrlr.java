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

package org.hypernomicon.query.ui;

import static org.hypernomicon.App.*;
import static org.hypernomicon.model.HyperDB.db;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.previewWindow.PreviewWindow.PreviewSource.*;
import static org.hypernomicon.query.GeneralQueries.*;
import static org.hypernomicon.query.Query.ItemOperator.*;
import static org.hypernomicon.query.QueryType.*;
import static org.hypernomicon.util.PopupDialog.DialogResult.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.view.cellValues.HyperTableCell.*;
import static org.hypernomicon.view.populators.Populator.CellValueType.*;
import static org.hypernomicon.view.tabs.HyperTab.TabEnum.*;
import static org.hypernomicon.view.wrappers.HyperTableColumn.HyperCtrlType.*;

import java.io.IOException;
import java.text.ParseException;
import java.util.*;
import java.util.function.Supplier;
import java.util.stream.IntStream;
import java.util.stream.Stream;

import org.hypernomicon.App;
import org.hypernomicon.HyperTask;
import org.hypernomicon.Const.PrefKey;
import org.hypernomicon.Const.TablePrefKey;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.relations.RelationSet.RelationType;
import org.hypernomicon.previewWindow.PreviewWindow;
import org.hypernomicon.query.*;
import org.hypernomicon.query.Query.ItemOperator;
import org.hypernomicon.query.RecordQueryRun.RunRow;
import org.hypernomicon.query.reports.ReportEngine;
import org.hypernomicon.query.reports.ReportTable;
import org.hypernomicon.query.sources.*;
import org.hypernomicon.testTools.FXTestSequencer;
import org.hypernomicon.view.HyperFavorites.QueryFavorite;
import org.hypernomicon.view.HyperFavorites.QueryRow;
import org.hypernomicon.view.MainCtrlr.OmniSearchMode;
import org.hypernomicon.view.cellValues.*;
import org.hypernomicon.view.mainText.MainTextCtrlr;
import org.hypernomicon.view.mainText.MainTextWrapper;
import org.hypernomicon.view.populators.*;
import org.hypernomicon.view.populators.QueryPopulator.QueryCell;
import org.hypernomicon.view.wrappers.*;
import org.hypernomicon.view.wrappers.OneTouchExpandableWrapper.CollapsedState;
import org.hypernomicon.util.PopupRobot;
import org.hypernomicon.util.boolEvaluator.BoolExpression;
import org.hypernomicon.util.file.FilePath;

import javafx.application.Platform;
import javafx.collections.FXCollections;
import javafx.concurrent.Worker.State;
import javafx.event.ActionEvent;
import javafx.event.EventHandler;
import javafx.fxml.FXML;
import javafx.fxml.FXMLLoader;
import javafx.geometry.Pos;
import javafx.scene.control.*;
import javafx.scene.control.Alert.AlertType;
import javafx.scene.layout.AnchorPane;
import javafx.scene.web.WebView;

import static org.junit.jupiter.api.Assertions.*;

//---------------------------------------------------------------------------

public final class QueryCtrlr extends QuerySubCtrlr
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @FXML private AnchorPane apResults;
  @FXML private Button btnResetFields;
  @FXML private SplitPane spMain, spLower;
  @FXML private TableView<HyperTableRow> tvFields;
  @FXML private TableView<ResultRow> tvResults;
  @FXML private TextField tfCustomLogic;
  @FXML private ToggleButton btnCustom, btnAnd, btnOr;
  @FXML private ToggleGroup tgLogic;

  private final List<ResultRow> resultsBackingList = new ArrayList<>();
  private final Map<HDT_Record, ResultRow> recordToRow = new HashMap<>();

  private final QueriesTabCtrlr queriesTabCtrlr;
  private final TabPane tabPane;

  private HyperTable htFields;
  private ReportTable reportTable;
  private QueryFavorite fav = null;
  private OneTouchExpandableWrapper lowerOneTouchExpandableWrapper;
  private HDT_Record curResult = null;

  private ResultsTable resultsTable;

  private boolean programmaticCustomLogicChange = false,
                  disableAutoShowDropdownList = false,
                  inRecordMode = true;

  public static final int ROW_NUMBER_COL_NDX = 0,
                          QUERY_TYPE_COL_NDX = 1,
                          QUERY_COL_NDX      = 2,
                          OPERAND_1_COL_NDX  = 3,
                          OPERAND_2_COL_NDX  = 4,
                          OPERAND_3_COL_NDX  = 5;

  static final int[] OPERAND_COL_INDICES = {OPERAND_1_COL_NDX, OPERAND_2_COL_NDX, OPERAND_3_COL_NDX};

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public List<ResultRow> results()        { return inReportMode() ? List.of() : Collections.unmodifiableList(resultsBackingList); }
  public boolean inReportMode()           { return inRecordMode == false; }

  void focusOnFields()                    { safeFocus(tvFields); }
  HDT_Record getRecord()                  { return curResult; }
  TableView<ResultRow> getResultsTV()     { return tvResults; }

  private void saveColumnWidths()         { HyperTable.saveColWidthsForTable(tvFields, tvFields.getColumns(), TablePrefKey.QUERY_FIELDS); }

  @Override void activate()        { apDescription.getChildren().setAll(webView); }
  @Override void executeOrSearch() { btnExecuteClick(true); }
  @Override void onTabClosing()    { saveColumnWidths(); }

  private static Query<?> getQuery(HyperTableRow row)      { return row.getCell(QUERY_COL_NDX) instanceof QueryCell queryCell ? queryCell.getQuery() : null; }
  private static QueryType getQueryType(HyperTableRow row) { return QueryType.codeToVal(row.getID(QUERY_TYPE_COL_NDX)); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  QueryCtrlr(QueriesTabCtrlr queriesTabCtrlr, WebView webView, TabPane tabPane)
  {
    super(webView);

    this.queriesTabCtrlr = queriesTabCtrlr;
    this.tabPane = tabPane;

    EventHandler<ActionEvent> onAction = event ->
    {
      queriesTabCtrlr.btnExecute.requestFocus();
      btnExecuteClick(true);
    };

    FXMLLoader loader = new FXMLLoader(App.class.getResource("query/Query.fxml"), null, null, klass -> this);

    try { tab = new Tab("New query", loader.load()); }
    catch (IOException e)
    {
      internalErrorPopup(90203);
      return;
    }

    tabPane.getTabs().add(tabPane.getTabs().size() - 1, tab);
    tab.setOnCloseRequest(event -> queriesTabCtrlr.deleteSubView((Tab) event.getSource()));

    forceToggleSelection(tgLogic);

    tfCustomLogic.textProperty().addListener((ob, oldValue, newValue) ->
    {
      if (programmaticCustomLogicChange || (newValue == null) || newValue.strip().equals(stripSafe(oldValue))) return;

      tgLogic.selectToggle(btnCustom);
    });

    htFields = new HyperTable(tvFields, QUERY_COL_NDX, true, "");

    HyperTable.loadColWidthsForTable(tvFields, tvFields.getColumns(), TablePrefKey.QUERY_FIELDS);

    htFields.autoCommitListSelections = true;

    htFields.addLabelColWithAlignment(hdtNone, Pos.CENTER);

    VariablePopulator queryTypePopulator = new VariablePopulator(() -> createQueryTypePopulator(true, true));

//---------------------------------------------------------------------------

    // Query type column with change handler

    htFields.addColAltPopulatorWithUpdateHandler(hdtNone, ctEditableLimitedDropDown, queryTypePopulator, (row, oldCellVal, newCellVal, nextColNdx, nextPopulator) ->
    {
      int rowNdx = tvFields.getItems().indexOf(row);

      row.setCellValue(ROW_NUMBER_COL_NDX, String.valueOf(rowNdx + 1), hdtNone);

      boolean tempDASD = disableAutoShowDropdownList;
      disableAutoShowDropdownList = true;

      int queryID = row.getID(QUERY_COL_NDX);
      QueryType queryType = QueryType.codeToVal(getCellID(newCellVal));

      if (queryType != null)
      {
        if (queryType == qtReport)
        {
          queryTypePopulator.setPopulator(tvFields.getItems().get(rowNdx + 1), createQueryTypePopulator(false, false));
        }
        else
        {
          if (rowNdx > 0)
          {
            queryTypePopulator.setPopulator(tvFields.getItems().get(rowNdx - 1), createQueryTypePopulator(false, true));
            queryTypePopulator.setPopulator(tvFields.getItems().get(rowNdx), createQueryTypePopulator(false, true));
          }

          queryTypePopulator.setPopulator(tvFields.getItems().get(rowNdx + 1), createQueryTypePopulator(false, true));
        }
      }

      boolean clearQueryAndOperands = (queryType == qtReport) ||
                                      (queryType == null) ||
                                      ((queryID != QUERY_ANY_FIELD_CONTAINS) &&
                                       (queryID != QUERY_WITH_NAME_CONTAINING) &&
                                       (queryID != QUERY_LIST_ALL) &&
                                       (queryID != QUERY_MATCHING_RECORD) &&
                                       (queryID != QUERY_MATCHING_STRING));

      if (clearQueryAndOperands)
        row.setCellValue(nextColNdx, "", nextPopulator.getRecordType(row)); // Blank out the query

      ((QueryPopulator)nextPopulator).setQueryType(row, queryType);

      if (clearQueryAndOperands)
        clearOperands(row, 1); // Blank out the operands

      disableAutoShowDropdownList = tempDASD;

      if ((clearQueryAndOperands || (queryID == QUERY_ANY_FIELD_CONTAINS)) && (disableAutoShowDropdownList == false) && (queryType != null))
        htFields.edit(row, QUERY_COL_NDX);
    });

//---------------------------------------------------------------------------

    // Query select column with change handler

    htFields.addColAltPopulatorWithUpdateHandler(hdtNone, ctEditableLimitedDropDown, new QueryPopulator(), (row, _, cellVal, nextColNdx, nextPopulator) ->
    {
      boolean tempDASD = disableAutoShowDropdownList;
      disableAutoShowDropdownList = true;

      Query<?> query = getQuery(row);

      if (queryChange(query, row))
        row.setCellValue(nextColNdx, "", nextPopulator.getRecordType(row));

      disableAutoShowDropdownList = tempDASD;

      if (disableAutoShowDropdownList || (query == null)) return;

      if (queryHasOperand(query, getQueryType(row), 1))
        htFields.edit(row, OPERAND_1_COL_NDX);
    });

//---------------------------------------------------------------------------

    // Operand 1 column with change handler

    htFields.addColAltPopulatorWithBothHandlers(hdtNone, ctEditableUnlimitedDropDown, new VariablePopulator(), onAction, (row, _, cellVal, nextColNdx, nextPopulator) ->
    {
      Query<?> query = getQuery(row);

      if (op1Change(query, cellVal, row))
      {
        boolean tempDASD = disableAutoShowDropdownList;
        disableAutoShowDropdownList = true;

        row.setCellValue(nextColNdx, "", nextPopulator.getRecordType(row));
        Populator nextPop = ((VariablePopulator) nextPopulator).getPopulator(row);

        disableAutoShowDropdownList = tempDASD;

        boolean autoShowNext = (tempDASD == false) && (HyperTableCell.isEmpty(cellVal) == false);  // Clearing operand 1 opens no other operand's dropdown list

        int op1ID = getCellID(cellVal); // This is the number corresponding to the Tag entered if this is a Tag column, or the number corresponding
                                        // to the relation if this is a relation column

        if ((op1ID >= 0) && (nextPop != null) && (nextPop.getValueType() == cvtOperand))
        {
          Query<?>.ItemOperatorHTC operatorCell = getOperatorCell(nextPop, itemOpEqualTo);

          if ((operatorCell == null) || (operatorCell.restrictedInput == false))
            operatorCell = getOperatorCell(nextPop, itemOpContain);

          if (operatorCell == null)
          {
            if (autoShowNext && queryHasOperand(query, getQueryType(row), 2, cellVal, GenericNonRecordHTC.blankCell))
              htFields.edit(row, OPERAND_2_COL_NDX);
          }
          else
          {
            row.setCellValue(nextColNdx, operatorCell);

            if (autoShowNext && queryHasOperand(query, getQueryType(row), 3, cellVal, operatorCell))
              htFields.edit(row, OPERAND_3_COL_NDX);
          }
        }
        else
        {
          if (autoShowNext && queryHasOperand(query, getQueryType(row), 2, cellVal, GenericNonRecordHTC.blankCell))
            htFields.edit(row, OPERAND_2_COL_NDX);
        }
      }
    });

//---------------------------------------------------------------------------

    // Operand 2 column with change handler

    htFields.addColAltPopulatorWithBothHandlers(hdtNone, ctEditableUnlimitedDropDown, new VariablePopulator(), onAction, (row, _, cellVal, nextColNdx, nextPopulator) ->
    {
      boolean tempDASD = disableAutoShowDropdownList;
      disableAutoShowDropdownList = true;

      Query<?> query = getQuery(row);

      if (op2Change(query, cellVal, row))
        row.setCellValue(nextColNdx, "", nextPopulator.getRecordType(row));

      disableAutoShowDropdownList = tempDASD;

      if (disableAutoShowDropdownList || HyperTableCell.isEmpty(cellVal)) return;  // Clearing operand 2 opens no dropdown list for operand 3

      if (queryHasOperand(query, getQueryType(row), 3, row.getCell(OPERAND_1_COL_NDX), cellVal))
        htFields.edit(row, OPERAND_3_COL_NDX);
    });

//---------------------------------------------------------------------------

    htFields.addColAltPopulatorWithActionHandler(hdtNone, ctEditableUnlimitedDropDown, new VariablePopulator(), onAction);

    htFields.getColumns().forEach(col -> col.setDontCreateNewRecord(true));

    htFields.addRefreshHandler(tabPane::requestLayout);

    htFields.addContextMenuItem("Remove this row", row -> (row != htFields.getLastRow()) && (htFields.dataRowCount() > 1), this::removeQueryRow);

    resultsTable = new ResultsTable(tvResults, this);
    tvResults.setItems(FXCollections.observableList(resultsBackingList));

    reportTable = new ReportTable(this);

    tvResults.getSelectionModel().selectedIndexProperty().addListener((ob, oldValue, newValue) ->
    {
      refreshView(newValue.intValue(), false);
      tabPane.requestLayout();
    });

    btnResetFields.setOnAction(event -> resetFields());

    switchToRecordMode();

    scaleNodeForDPI(spMain);
    setFontSize(spMain);

    Platform.runLater(() ->
    {
      Supplier<String> fieldsDescSupplier  = () -> inRecordMode ? "query fields"  : "report fields",
                       resultsDescSupplier = () -> inRecordMode ? "query results" : "report results",
                       detailsDescSupplier = () -> inRecordMode ? "description of currently selected record" : "report result details";

      OneTouchExpandableWrapper.wrap(spMain, fieldsDescSupplier, resultsDescSupplier, 0.35, CollapsedState.Expanded);
      lowerOneTouchExpandableWrapper = OneTouchExpandableWrapper.wrap(spLower, resultsDescSupplier, detailsDescSupplier, 0.55, CollapsedState.ShowingOnlyFirstRegion);
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static Query<?>.ItemOperatorHTC getOperatorCell(Populator pop, ItemOperator operator)
  {
    return pop.getChoiceByID(operator.favID) instanceof Query<?>.ItemOperatorHTC operatorCell ? operatorCell : null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static Populator createQueryTypePopulator(boolean includeReport, boolean includeRecordTypes)
  {
    EnumSet<QueryType> queryTypes = includeRecordTypes ? EnumSet.allOf(QueryType.class) : EnumSet.of(qtReport);

    if (includeReport == false) queryTypes.remove(qtReport);

    return Populator.createWithIDMatching(cvtQueryType, queryTypes.stream()
      .map(queryType -> new GenericNonRecordHTC(queryType.getCode(), queryType.getCaption(), queryType.getRecordType()))
      .toList());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Removes the row and renumbers the rows after it, rewriting the numbers in the custom logic expression
   * so that each still refers to the row it did. A row the expression refers to is not removed, even when
   * And or Or is selected, because the expression is used again if Custom is selected.
   * <p>
   * A row left on its own gets back the full list of query types. Once a second row has a query type,
   * neither row's list includes Report, which needs a row to itself.
   */
  private void removeQueryRow(HyperTableRow row)
  {
    int rowNum = tvFields.getItems().indexOf(row) + 1;
    String customLogic = tfCustomLogic.getText();

    if (BoolExpression.refersToVar(customLogic, rowNum))
    {
      falseWithErrorPopup("Row " + rowNum + " cannot be removed because the custom logic expression refers to it.\n" +
                          "Take it out of the expression, then remove the row.", tfCustomLogic);
      return;
    }

    htFields.removeRow(row);

    for (int rowNdx = 0; rowNdx < htFields.dataRowCount(); rowNdx++)
      htFields.getRow(rowNdx).setCellValue(ROW_NUMBER_COL_NDX, String.valueOf(rowNdx + 1), hdtNone);

    if (htFields.dataRowCount() == 1)
    {
      HyperTableRow onlyRow = htFields.getRow(0);
      VariablePopulator queryTypePopulator = onlyRow.getPopulator(QUERY_TYPE_COL_NDX);

      queryTypePopulator.initRow(onlyRow);
    }

    programmaticCustomLogicChange = true;
    tfCustomLogic.setText(BoolExpression.renumberAfterRemovingVar(customLogic, rowNum));
    programmaticCustomLogicChange = false;

    htFields.doExternalRefresh();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void refreshView(boolean activatingTab)
  {
    if (inRecordMode)
      refreshView(tvResults.getSelectionModel().getSelectedIndex(), activatingTab);
    else
    {
      ui.updateBottomPanel(false, false);

      webView.getEngine().loadContent(reportTable.getHtmlForCurrentRow());

      setPreview();
    }

    if (activatingTab) tvResults.refresh();
    tabPane.requestLayout();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void refreshView(int selRowNdx, boolean activatingTab)
  {
    curResult = (resultsBackingList.isEmpty() || selRowNdx < 0) ? null : resultsBackingList.get(selRowNdx).getRecord();

    ui.updateBottomPanel(false, false);

    if (curResult == null)
    {
      webView.getEngine().loadContent("");
    }
    else
    {
      int scrollPos = queriesTabCtrlr.getUseTextViewInfo() ? queriesTabCtrlr.getView().getTextInfo().scrollPos : (activatingTab ? scrollPosPriorToBeingDeactivated : 0);

      MainTextWrapper.setReadOnlyHTML(HDT_Record.getDescHtml(curResult), webView.getEngine(), scrollPos, ui.currentFindInDescriptionText().isBlank() ? getRecordsToHilite() : null);
    }

    setPreview();

    queriesTabCtrlr.setFavNameToggle(fav != null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void setPreview()
  {
    if ((inReportMode() == false) && (curResult instanceof HDT_RecordWithFilePath recordWithFilePath))
      PreviewWindow.setPreview(pvsQueriesTab, recordWithFilePath);
    else
      PreviewWindow.clearPreview(pvsQueriesTab);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void setRecord(HDT_Record record)
  {
    ResultRow targetRow = record == null ? null : recordToRow.get(record);
    if (targetRow == null) return;

    int ndx = resultsBackingList.indexOf(targetRow);
    if (ndx == -1) return;

    tvResults.getSelectionModel().clearAndSelect(ndx);
    HyperTable.scrollToSelection(tvResults, false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Executes a search based on the provided parameters.
   *
   * @param doSearch If true, performs the search; if false, skips the search, invokes the favorite if one was passed in, and returns false.
   * @param type The type of query to be executed. Either this parameter should be null or newFav should be.
   * @param query The query ID to be executed. Pass in -1 if newFav is non-null.
   * @param newFav The favorite query to be invoked, if any. Should be left null if type and query parameters are used.
   * @param op1 The first operand for the query.
   * @param op2 The second operand for the query.
   * @param caption The caption to set for the query sub-tab within the Queries tab.
   * @return True if the query ran successfully, regardless of whether there were any results;
   * false if the query did not run, encountered an error during execution, or was cancelled by the user.
   */
  boolean showSearch(boolean doSearch, QueryType type, int query, QueryFavorite newFav, HyperTableCell op1, HyperTableCell op2, String caption)
  {
    if ((type != qtReport) && db.isOffline()) return false;

    if (newFav != null)
    {
      if ((type != null) || (query != -1))
        return falseWithInternalErrorPopup(82467);

      fav = newFav;
      invokeFavorite(newFav);
    }
    else if ((type == null) || (query < 0))
    {
      return falseWithInternalErrorPopup(82468);
    }

    fav = newFav;

    // Set tab caption early so it applies even when doSearch is false (e.g.,
    // a favorite without auto-exec). Favorited tabs get "★ favName" regardless
    // of the supplied caption; otherwise use the supplied caption if any.

    if (fav != null)
      tab.setText("★ " + fav.name);
    else if (strNotNullOrBlank(caption))
      tab.setText(caption);

    if (doSearch == false)
    {
      Platform.runLater(tabPane::requestLayout);
      return false;
    }

    if (type != null)
    {
      disableAutoShowDropdownList = true;

      htFields.clear();
      HyperTableRow row = htFields.newDataRow();

      htFields.selectID(QUERY_TYPE_COL_NDX, row, type.getCode());
      htFields.selectID(QUERY_COL_NDX     , row, query);

      if (op1 != null)
      {
        if (getCellID(op1) > 0)
          htFields.selectID(OPERAND_1_COL_NDX, row, getCellID(op1));
        else if (getCellText(op1).isEmpty())
          htFields.selectType(OPERAND_1_COL_NDX, row, getCellType(op1));
        else
          row.setCellValue(OPERAND_1_COL_NDX, op1);
      }

      if (op2 != null)
      {
        if (getCellID(op2) > 0)
          htFields.selectID(OPERAND_2_COL_NDX, row, getCellID(op2));
        else if (getCellText(op2).isEmpty())
          htFields.selectType(OPERAND_2_COL_NDX, row, getCellType(op2));
        else
          row.setCellValue(OPERAND_2_COL_NDX, op2);
      }

      disableAutoShowDropdownList = false;

      htFields.selectRow(0);
    }

    return btnExecuteClick(caption.isEmpty());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void btnFavoriteClick()
  {
    if (db.isOffline()) return;

    if (fav == null)
    {
      NewQueryFavDlgCtrlr ctrlr = new NewQueryFavDlgCtrlr("");

      if (ctrlr.showModal() == false) return;

      fav = favoriteFromFields(ctrlr.getNewName(), ctrlr.getAutoExec());

      ui.mnuQueries.getItems().add(fav);

      queriesTabCtrlr.setFavNameToggle(true);
      tab.setText("★ " + fav.name);
    }

    else
    {
      NewQueryFavDlgCtrlr ctrlr = new NewQueryFavDlgCtrlr(fav);
      boolean saved = ctrlr.showModal();

      if (ctrlr.wasRemoveClicked())
      {
        fav.removeFromList(ui.mnuQueries.getItems());
        fav = null;

        queriesTabCtrlr.setFavNameToggle(false);
        setCaption();  // revert tab caption to a query-derived label
      }
      else if (saved)
      {
        // Dialog mutated fav.name in place via fav.rename(). Refresh tab caption.

        tab.setText("★ " + fav.name);
      }
      else
      {
        return;  // user cancelled
      }
    }

    ui.updateFavorites();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a new favorite holding this tab's rows and its And, Or or custom logic. Each cell is kept as
   * its ID, text and record type alone, as a favorite read back from the database's settings holds it, so
   * the favorite holds no query instance or operator cell of this tab's; reopening it matches each cell to
   * the new row's own choices by ID.
   */
  private QueryFavorite favoriteFromFields(String name, boolean autoExec)
  {
    QueryFavorite newFav = tgLogic.getSelectedToggle() == btnCustom ?
      new QueryFavorite(name, autoExec, tfCustomLogic.getText().strip(), false)
    :
      new QueryFavorite(name, autoExec, "", tgLogic.getSelectedToggle() == btnOr);

    htFields.dataRows().forEach(row ->
    {
      QueryRow queryRow = new QueryRow();

      for (int colNdx = QUERY_TYPE_COL_NDX; colNdx <= OPERAND_3_COL_NDX; colNdx++)
      {
        HyperTableCell cell = row.getCell(colNdx);
        queryRow.setCell(colNdx - QUERY_TYPE_COL_NDX, getCellID(cell), getCellText(cell), getCellType(cell));
      }

      newFav.rows.add(queryRow);
    });

    return newFav;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void invokeFavorite(QueryFavorite fav)
  {
    this.fav = fav;

    if (db.isOffline()) return;

    disableAutoShowDropdownList = true;

    htFields.clear();

    htFields.buildRows(fav.rows, (row, queryRow) ->
    {
      for (int colNdx = QUERY_TYPE_COL_NDX; colNdx <= OPERAND_3_COL_NDX; colNdx++)
        row.setCellValue(colNdx, queryRow.cells[colNdx - QUERY_TYPE_COL_NDX]);
    });

    programmaticCustomLogicChange = true;
    tfCustomLogic.setText(fav.customLogic);
    programmaticCustomLogicChange = false;

    tgLogic.selectToggle(fav.customLogic.isBlank() ? (fav.orLogic ? btnOr : btnAnd) : btnCustom);

    refreshView(false);
    htFields.selectRow(0);

    disableAutoShowDropdownList = false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void setCaption()
  {
    // A favorited tab's caption is "★ favName"; don't overwrite it. The
    // btnFavoriteClick remove branch explicitly calls this method to revert
    // the caption to a query-derived label after unfavoriting (at which
    // point fav is already null, so we fall through).

    if (fav != null) return;

    htFields.dataRows().forEach(row ->
    {
      for (int colNdx = OPERAND_3_COL_NDX; colNdx >= QUERY_COL_NDX; colNdx--)
      {
        String text = row.getText(colNdx);
        if (strNotNullOrBlank(text))
        {
          tab.setText(text);
          break;
        }
      }
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void switchToReportMode()
  {
    if (inRecordMode == false) return;

    removeFromParent(tvResults);
    reportTable.setParent(apResults);

    inRecordMode = false;
    curResult = null;

    webView.getEngine().loadContent("");
    ui.updateBottomPanel(false, true);
    queriesTabCtrlr.updateCB(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void switchToRecordMode()
  {
    if (inRecordMode) return;

    reportTable.removeFromParent();
    addToParent(tvResults, apResults);

    inRecordMode = true;

    webView.getEngine().loadContent("");
    ui.updateBottomPanel(false, false);
    queriesTabCtrlr.updateCB(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Generate the report selected in {@code row}.
   * @return True if the report was generated, regardless of whether it has any rows;
   * false if the row does not select a known report, or generating it failed or was cancelled by the user.
   */
  private boolean executeReport(HyperTableRow row, boolean setCaption)
  {
    switchToReportMode();

    if (setCaption)
      setCaption();

    ReportEngine reportEngine = ReportEngine.createEngine(row.getID(QUERY_COL_NDX));

    if (reportEngine == null)
    {
      reportTable.clear();
      return false;
    }

    reportTable.format(reportEngine);

    if (new HyperTask("GenerateReport", "Generating report...") { @Override protected void call() throws HyperDataException, CancelledTaskException
    {
      reportEngine.generate(this, row.getCell(OPERAND_1_COL_NDX), row.getCell(OPERAND_2_COL_NDX), row.getCell(OPERAND_3_COL_NDX));

    }}.setShowDialogImmediately(true).runWithProgressDialog() != State.SUCCEEDED) return false;

    reportTable.inject(reportEngine);

    if (reportEngine.autoShowDescription() && (reportEngine.getRows().size() > 0))
      lowerOneTouchExpandableWrapper.setCollapsedState(CollapsedState.Expanded);

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Execute a query.
   * @param setCaption Whether to set the caption of this query sub-tab within the Queries tab
   * @return True if the query ran successfully, regardless of whether there were any results;
   * false if the query did not run, encountered an error during execution, or was cancelled by the user.
   */
  private boolean btnExecuteClick(boolean setCaption)
  {
    for (HyperTableRow row : htFields.dataRows())
    {
      if (QueryType.codeToVal(row.getID(QUERY_TYPE_COL_NDX)) == qtReport)
        return executeReport(row, setCaption);
    }

    if (db.isOffline()) return false;

    switchToRecordMode();

    boolean showDesc    = false,
            customLogic = (tgLogic.getSelectedToggle() == btnCustom),
            orLogic     = (tgLogic.getSelectedToggle() == btnOr    );

    if (customLogic && tfCustomLogic.getText().isBlank())
      return falseWithErrorPopup("No custom evaluation logic expression has been entered.", tfCustomLogic);

    BoolExpression customExpression;

    try
    {
      customExpression = customLogic ? BoolExpression.create(tfCustomLogic.getText()) : null;
    }
    catch (ParseException e)
    {
      return falseWithErrorPopup("Error while parsing custom logic expression: " + getThrowableMessage(e), tfCustomLogic);
    }

    Map<HyperTableRow, Query<?>> queries = new LinkedHashMap<>();
    List<RunRow> runRows = new ArrayList<>();

    for (HyperTableRow row : htFields.dataRows())
    {
      if (row.getID(QUERY_COL_NDX) < 0) continue;

      Query<?> query = getQuery(row);

      if (query == null) continue;

      if (query.needsMentionsIndex() && (db.waitUntilRebuildIsDone() == false))
        return false;

      queries.put(row, query);
      runRows.add(new RunRow(tvFields.getItems().indexOf(row) + 1, row, getQueryType(row), query,
                             row.getCell(OPERAND_1_COL_NDX), row.getCell(OPERAND_2_COL_NDX), row.getCell(OPERAND_3_COL_NDX)));

      if (query.autoShowDescription())
        showDesc = true;
    }

    RecordQueryRun run = new RecordQueryRun(runRows);

    resultsTable.reset(this);
    recordToRow.clear();
    webView.getEngine().loadContent("");

    if (setCaption)
      setCaption();

    QuerySource combinedSource = run.combinedSource();

    tvResults.setItems(FXCollections.emptyObservableList());

    // Evaluate record queries

    boolean succeeded = new HyperTask("Query", "Running query...", combinedSource.size())
    {
      @Override protected void call() throws CancelledTaskException, HyperDataException
      {
        resultsBackingList.clear();

        run.evaluate(customExpression, orLogic, () -> incrementAndUpdateProgress(50), record -> addRecord(record, false));
      }
    }.setShowDialogImmediately(true).addDoneHandler(run::cleanup).runWithProgressDialog() == State.SUCCEEDED;

    if (succeeded == false)
      resultsBackingList.clear();

    Platform.runLater(() -> tvResults.setItems(FXCollections.observableList(resultsBackingList)));

    if (succeeded == false) return false;

    resultsTable.addExtraColumnsToTable(queries);

    if (showDesc)
      lowerOneTouchExpandableWrapper.setCollapsedState(CollapsedState.Expanded);

    boolean focusOnFirstResult = false;

    if (resultsBackingList.isEmpty() == false)
    {
      if (collEmpty(getRecordsToHilite()) == false)
      {
        ui.switchToRecordSearch();

        if (showDesc)
          focusOnFirstResult = true;

        refreshView(false);
      }
      else
      {
        refreshView(false);

        String textToHilite = getTextToHilite();
        if (textToHilite.isBlank() == false)
        {
          ui.findInDescription(textToHilite);

          if (showDesc)
            focusOnFirstResult = true;
        }
      }
    }
    else
      refreshView(false);

    if (focusOnFirstResult) Platform.runLater(() ->
    {
      safeFocus(tvResults);
      tvResults.getSelectionModel().selectFirst();
    });

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void addRecord(HDT_Record record, boolean addToObsList)
  {
    resultsTable.addColumnsForRecord(record, addToObsList);

    ResultRow row = new ResultRow(record);
    recordToRow.put(record, row);

    if (addToObsList)
    {
      tvResults.getItems().add(row);
      refreshView(false);
    }
    else
      resultsBackingList.add(row);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean queryHasOperand(Query<?> query, QueryType queryType, int opNum)
  {
    return queryHasOperand(query, queryType, opNum, GenericNonRecordHTC.blankCell, GenericNonRecordHTC.blankCell);
  }

  private static boolean queryHasOperand(Query<?> query, QueryType queryType, int opNum, HyperTableCell op1, HyperTableCell op2)
  {
    return (queryType != qtReport) && query.hasOperand(opNum, op1, op2);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Determines the record(s) to highlight based on the query rows in the table.
   * <p>
   * This method iterates through all data rows in the table and examines their query type.
   * It prioritizes finding records associated with the <code>qtAllRecords</code> query type, and if no such
   * records are found, it returns the first matching set of records for a non-report query type.
   *
   * @return The record(s) to highlight. Returns the first matching set of records for an all-records query
   *         if available. Otherwise, returns the first matching set of records.
   */
  Set<HDT_Record> getRecordsToHilite()
  {
    Set<HDT_Record> altSet = null;

    for (HyperTableRow row : htFields.dataRows())
    {
      int queryTypeID = row.getID(QUERY_TYPE_COL_NDX);
      Set<HDT_Record> set = getRecordsToHiliteForQueryRow(row);

      if ((queryTypeID == qtAllRecords.getCode()) && (collEmpty(set) == false))
        return set;

      if ((altSet == null) && (queryTypeID != qtReport.getCode()))
        altSet = set;
    }

    return altSet;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static Set<HDT_Record> getRecordsToHiliteForQueryRow(HyperTableRow row)
  {
    switch (row.getID(QUERY_COL_NDX))
    {
      case QUERY_LINKING_TO_RECORD : case QUERY_MATCHING_RECORD :
      {
        HDT_Record record = HyperTableCell.getRecord(row.getCell(OPERAND_2_COL_NDX));
        if (record instanceof HDT_Concept concept) return Set.of(concept.term.get());
        return record == null ? Set.of() : Set.of(record);
      }
      case QUERY_MATCHING_WORK_OR_SUBWORKS :
      {
        HDT_Work rootWork = HyperTableCell.getRecord(row.getCell(OPERAND_1_COL_NDX));
        Set<HDT_Record> set = new HashSet<>();
        Deque<HDT_Work> queue = new ArrayDeque<>();
        queue.add(rootWork);

        while (queue.isEmpty() == false)
        {
          HDT_Work curWork = queue.poll();

          if (set.add(curWork))
            queue.addAll(curWork.subWorks);
        }

        return set;
      }
      default :
        break;
    }

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String getTextToHilite()
  {
    for (HyperTableRow row : htFields.dataRows())
    {
      if (row.getID(QUERY_COL_NDX) > -1)
      {
        for (int colNdx : OPERAND_COL_INDICES)
        {
          if (((VariablePopulator) htFields.getPopulator(colNdx)).getRestricted(row) == false)
          {
            String cellText = getCellText(row.getCell(colNdx));
            if (strNotNullOrBlank(cellText))
              return cellText;
          }
        }
      }
    }

    return "";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void clearOperands(HyperTableRow row, int startOpNum)
  {
    if (startOpNum > 3)
      return;

    if (startOpNum < 1)
    {
      internalErrorPopup(90087);
      return;
    }

    if (startOpNum == 1) clearOperand(row, 1);
    if (startOpNum <= 2) clearOperand(row, 2);
    clearOperand(row, 3);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean clearingOperand = false;

  private static void clearOperand(HyperTableRow row, int opNum)
  {
    boolean wasClearingOperand = clearingOperand;
    clearingOperand = true;

    VariablePopulator vp = row.getPopulator(opNum + QUERY_COL_NDX);
    vp.setPopulator(row, null);
    vp.setRestricted(row, true);
    row.setCellValue(opNum + QUERY_COL_NDX, "", hdtNone);

    clearingOperand = wasClearingOperand;
  }
//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Returns true if subsequent cells need to be updated

  private boolean queryChange(Query<?> query, HyperTableRow row)
  {
    if (db.isOffline()) return false;

    if (getQueryType(row) == qtReport) return true;

    clearOperands(row, 1);

    return (query == null) || checkRecordOperands(query, row, query.initRow(row, htFields.getPopulator(OPERAND_1_COL_NDX), htFields.getPopulator(OPERAND_2_COL_NDX), htFields.getPopulator(OPERAND_3_COL_NDX)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Returns true if subsequent cells need to be updated

  private boolean op1Change(Query<?> query, HyperTableCell op1, HyperTableRow row)
  {
    if (clearingOperand || db.isOffline()) return false;

    if ((query == null) || (getQueryType(row) == qtReport)) return true;

    return checkRecordOperands(query, row, query.op1Change(op1, row, htFields.getPopulator(OPERAND_1_COL_NDX), htFields.getPopulator(OPERAND_2_COL_NDX), htFields.getPopulator(OPERAND_3_COL_NDX)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Returns true if subsequent cells need to be updated

  private boolean op2Change(Query<?> query, HyperTableCell op2, HyperTableRow row)
  {
    if (clearingOperand || db.isOffline()) return false;

    if ((query == null) || (getQueryType(row) == qtReport)) return true;

    HyperTableCell op1 = row.getCell(OPERAND_1_COL_NDX);

    return checkRecordOperands(query, row, query.op2Change(op1, op2, row, htFields.getPopulator(OPERAND_1_COL_NDX), htFields.getPopulator(OPERAND_2_COL_NDX), htFields.getPopulator(OPERAND_3_COL_NDX)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Reports an internal error if the query has given an operand a record populator without saying, in
   * {@link Query#isRecordOperand isRecordOperand}, that the operand holds records: a query favorite
   * would then leave the operand's record alone when the record is deleted or its ID changes. It takes
   * the result of the query's operand setup and returns it unchanged, so it wraps that call.
   */
  private boolean checkRecordOperands(Query<?> query, HyperTableRow row, boolean needsUpdate)
  {
    if (IntStream.rangeClosed(1, 3).anyMatch(opNum -> (htFields.getPopulator(opNum + QUERY_COL_NDX).getValueType(row) == cvtRecord) &&
                                                      (query.isRecordOperand(opNum) == false)))
      internalErrorPopup(90232);

    return needsUpdate;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void resetFields()
  {
    disableAutoShowDropdownList = true;

    htFields.clear();

    HyperTableRow row = htFields.newDataRow();
    htFields.selectID(QUERY_TYPE_COL_NDX, row, qtAllRecords.getCode());
    htFields.selectID(QUERY_COL_NDX, row, QUERY_ANY_FIELD_CONTAINS);
    htFields.selectRow(row);

    disableAutoShowDropdownList = false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override void removeRecord(HDT_Record record)
  {
    recordToRow.remove(record);
    tvResults.getItems().removeIf(row -> row.getRecord() == record);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override void onTabSelected(QueriesTabCtrlr queriesTabCtrlr)
  {
    activate();
    queriesTabCtrlr.updateCB(this);
    refreshView(true);
    queriesTabCtrlr.setQueryToolbarVisible(true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override void onClear(TabPane tabPane)
  {
    saveColumnWidths();
    tabPane.getTabs().remove(getTab());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A row the query favorites test sets up through the same change handlers as a user's choices.
   * Operand 3 is the record with the given ID, or the given text if the ID is -1.
   */
  private record TestRow(QueryType queryType, int queryID, int op1ID, ItemOperator operator, int op3ID, String op3Text) { }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Runs an automated test sequence covering the Queries tab: query favorites reopened in a new query tab,
   * in the same session and after the database is saved, closed and opened again, the row numbers a
   * custom expression refers to after a row is removed, searches for mentions while the mentions index is
   * rebuilding, and how each shape of query sets up its operands. Invoked from the Test Console with the transient
   * test database loaded. At the end the test deletes its records and its favorite, and if it saved the
   * database on the way, saves it again.
   * <p>
   * The first favorite is saved from a tab with two "where field" rows for work records, each searching
   * titles for its own text, combined with Or. That tab is never run, so its query instances never receive
   * any search text. The favorite keeps only each cell's ID, text and record type (see
   * {@link #favoriteFromFields favoriteFromFields}), and each row of the tab the favorite reopens in must
   * run with an instance of its own: a row evaluating through the original tab's instance would search
   * with no text, and rows sharing one instance would both search for the last row's text.
   * <p>
   * The second favorite's operands are fields, a relation, operators, a record and text, and a custom
   * expression combines its rows. It is added to the Favorites menu, and the database is saved, closed and
   * opened again, which reads the favorite back from the database's settings with each cell rebuilt from
   * its ID, record type and text. Reopening it must match every cell to a choice in the new row's own
   * lists, or a row would select nothing. One of its operands is a work whose name holds a vertical tab, a
   * character XML does not allow: the save must succeed, and the cell must come back with U+FFFD in its
   * place, as the work's name does.
   * <p>
   * Last, a tab with four rows, combined by a custom expression naming the first and third, has its second
   * row removed through the row's "Remove this row" menu item. The numbers shown must then run from 1
   * without a gap, and the expression must be rewritten to name the same rows, so it still finds the same
   * works. Removing a row the expression names must be refused with a popup. Once removals leave one row,
   * that row cannot be removed, and Report must be offered as its query type again; a report row cannot be
   * removed either. The table's columns must not be sortable, since sorting would reorder the rows without
   * renumbering them.
   * <p>
   * Then a search for descriptions mentioning a record, started the way the main window's command starts
   * it while the mentions index is rebuilding, must wait for the rebuild and find the mention. Cancelling
   * that wait must stop the search but not the rebuild, so a later search still finds the mention.
   * <p>
   * Then rows of each shape of query are set up one at a time, each cell chosen through the change
   * handlers: what each operand offers, which operator is preselected, which operands are cleared when an
   * earlier one changes, and which queries and operands are kept when the query type changes. Choosing an
   * operand's value must open the next operand's dropdown list, and clearing the value must open none.
   * <p>
   * Then the main window's search commands are started the way the user starts them: Enter in the search
   * box for all records in each of its modes, the search button's two find commands with the box for all
   * records and with the box for works, and the Mentions button. Each must open a query tab with the right
   * row and results; a search for works by name that finds one work must go to it, and one that finds none
   * must close its tab, go back and say so, as the Mentions button must on a record nothing mentions.
   * <p>
   * Last, the main window's Delete command is given two people who are authors of works. Its confirmation
   * must say how many works the person's name will remain in. Answering No must keep the person, and answering
   * Yes must leave each of the person's works the name, as an author without a person record, with the role
   * the person had in it.
   */
  public static void runTests()
  {
    if (db.isOffline())
    {
      errorPopup("No database is currently loaded.");
      return;
    }

    String workPrefix = "Query favorite test", reloadedFavName = "Query favorite reload test", reloadedFavLogic = "(1 or 2) or 3", deltaSearchKey = "Querytestdeltakey",
           personLastName = "Favorite test", entryToken = "Querytestentrytoken";

    if ((findFavorite(reloadedFavName) != null) || db.works.stream().anyMatch(work -> work.name().startsWith(workPrefix)) ||
        db.persons.stream().anyMatch(person -> person.getLastName().equals(personLastName)))
    {
      errorPopup("Records or a favorite from an earlier run of this test are still in the database. Delete them and try again.");
      return;
    }

    PopupRobot.setActive(true);
    PopupRobot.clear();

    HDT_Work alphaWork   = db.createNewBlankRecord(hdtWork),
             bravoWork   = db.createNewBlankRecord(hdtWork),
             charlieWork = db.createNewBlankRecord(hdtWork),
             deltaWork   = db.createNewBlankRecord(hdtWork);

    HDT_Person lima = db.createNewBlankRecord(hdtPerson),
               mike = db.createNewBlankRecord(hdtPerson);

    alphaWork  .setName(workPrefix + " alpha");
    bravoWork  .setName(workPrefix + " bravo");
    charlieWork.setName(workPrefix + " charlie");
    deltaWork  .setName(workPrefix + " delta");

    lima.setName(new PersonName("Lima", personLastName));
    mike.setName(new PersonName("Mike", personLastName));

    bravoWork  .getAuthors().add(lima);
    charlieWork.getAuthors().add(mike);

    // Opening the database again replaces every record object, so the steps after that find the records by ID

    int alphaID = alphaWork.getID(), bravoID = bravoWork.getID(), charlieID = charlieWork.getID(), deltaID = deltaWork.getID(), limaID = lima.getID(), mikeID = mike.getID();

    List<TestRow> sessionRows  = List.of(new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test alpha"),
                                         new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test bravo")),

                  reloadedRows = List.of(new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test alpha"),
                                         new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagAuthor.num                        , itemOpEqualTo, limaID   , ""),
                                         new TestRow(qtPersons, QUERY_WHERE_RELATIVE, RelationType.rtAuthorOfWork.getCode(), itemOpEqualTo, charlieID, "")),

                  numberedRows = List.of(new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test alpha"),
                                         new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test bravo"),
                                         new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test charlie"),
                                         new TestRow(qtWorks  , QUERY_WHERE_FIELD   , tagTitle .num                        , itemOpContain, -1       , "favorite test delta"));

    // Cross-step state: the tabs the test opens (those the main window's search commands open in a list of
    // their own), the first favorite, the second favorite's cells as saved, and whether the test has saved the
    // database

    QueryCtrlr[] savedFromTab = new QueryCtrlr[1], reopenedTab = new QueryCtrlr[1], reloadSourceTab = new QueryCtrlr[1], reloadedTab = new QueryCtrlr[1],
                 numberedTab = new QueryCtrlr[1], mentionsTab = new QueryCtrlr[1], wiringTab = new QueryCtrlr[1];
    List<QueryCtrlr> searchTabs = new ArrayList<>();
    QueryFavorite[] sessionFav = new QueryFavorite[1];
    List<String> savedFavCells = new ArrayList<>();
    boolean[] savedToDisk = { false };

    FXTestSequencer seq = new FXTestSequencer();

    seq.setFinalizer(() -> runDelayedInFXThread(1, 200, () ->
    {
      List<QueryCtrlr> tabs = new ArrayList<>(searchTabs.reversed());
      tabs.addAll(Arrays.asList(wiringTab[0], mentionsTab[0], numberedTab[0], reloadedTab[0], reloadSourceTab[0], reopenedTab[0], savedFromTab[0]));

      for (QueryCtrlr ctrlr : tabs)
      {
        if ((ctrlr == null) || (ctrlr.tabPane.getTabs().contains(ctrlr.getTab()) == false)) continue;

        ctrlr.tabPane.getSelectionModel().select(ctrlr.getTab());
        ctrlr.queriesTabCtrlr.closeCurrentView();
      }

      ui.typeInOmniSearchBoxForTesting(OmniSearchMode.asYouType, "");  // Leave nothing the test typed in the search box

      if (db.isOnline())
      {
        nullSwitch(findFavorite(reloadedFavName), fav -> fav.removeFromList(ui.mnuQueries.getItems()));
        ui.updateFavorites();

        Stream.<HDT_Record>of(db.works.getByID(alphaID), db.works.getByID(bravoID), db.works.getByID(charlieID), db.works.getByID(deltaID),
                              db.persons.getByID(limaID), db.persons.getByID(mikeID))
              .filter(Objects::nonNull)
              .forEach(db::deleteRecord);

        if (savedToDisk[0])
          ui.saveAllToXML(false, false, false, false);  // Leave the database on disk as it was before the test
      }

      PopupRobot.setActive(false);
      PopupRobot.clear();
    }));

    seq.setDelayMS(400)

      // The first favorite: a tab with its rows and Or logic, never run, and the favorite saved from it

      .thenRun(() ->
      {
        savedFromTab[0] = openTestTab();
        savedFromTab[0].setUpTestRows(sessionRows);
        savedFromTab[0].tgLogic.selectToggle(savedFromTab[0].btnOr);

        assertTestRows(savedFromTab[0], sessionRows, "original tab");

        sessionFav[0] = savedFromTab[0].favoriteFromFields("Query favorite test", false);
      })

      // Reopen the favorite the way its Favorites menu item does; with auto-execute off, it is not run

      .thenRunAfterDelay(() -> reopenedTab[0] = newTab(sessionFav[0]::fire))

      // The favorite holds no cell tied to a query instance, the reopened rows match the saved ones, and
      // each has a query instance of its own rather than the one in the same row of the tab the favorite
      // was saved from

      .thenRunAfterDelay(() ->
      {
        assertTestRows(reopenedTab[0], sessionRows, "reopened tab");
        assertSame(reopenedTab[0].btnOr, reopenedTab[0].tgLogic.getSelectedToggle(), "The rows of the reopened tab are not combined with Or.");

        List<HyperTableRow> savedFromRows = savedFromTab[0].htFields.dataRowStream().toList(),
                            rows          = reopenedTab[0] .htFields.dataRowStream().toList();

        for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
        {
          for (HyperTableCell cell : sessionFav[0].rows.get(rowNdx).cells)
            assertFalse((cell instanceof QueryCell) || (cell instanceof Query<?>.ItemOperatorHTC), "Row " + (rowNdx + 1) + " of the favorite holds a cell tied to a query instance.");

          assertNotSame(getQuery(savedFromRows.get(rowNdx)), getQuery(rows.get(rowNdx)), "Row " + (rowNdx + 1) + " of the reopened tab uses the query instance of the tab the favorite was saved from.");
        }
      })

      // Run it: each row finds the work whose title contains its own text, and the charlie work, which
      // contains neither, is not found

      .thenRunAfterDelay(() -> assertRunFinds(reopenedTab[0], "The reopened favorite", alphaWork, bravoWork))

      // The second favorite: a tab with its rows and its custom expression, and the favorite added to the
      // Favorites menu. The charlie work, its third row's operand, first gets a vertical tab in its name, as
      // a title imported from a document with a line break in it can have. The favorite saves the name as
      // that operand's text, so the save below writes the character to the database's settings.

      .thenRunAfterDelay(() ->
      {
        charlieWork.setName(workPrefix + " charlie\u000Bsubtitle");

        reloadSourceTab[0] = openTestTab();
        reloadSourceTab[0].setUpTestRows(reloadedRows);
        reloadSourceTab[0].tfCustomLogic.setText(reloadedFavLogic);
        reloadSourceTab[0].tgLogic.selectToggle(reloadSourceTab[0].btnCustom);

        assertTestRows(reloadSourceTab[0], reloadedRows, "tab the second favorite is saved from");

        QueryFavorite fav = reloadSourceTab[0].favoriteFromFields(reloadedFavName, false);

        ui.mnuQueries.getItems().add(fav);
        savedFavCells.addAll(cellDescriptions(fav));

        assertTrue(savedFavCells.stream().anyMatch(desc -> desc.indexOf('\u000B') >= 0), "No cell of the second favorite holds the charlie work's name with its vertical tab.");
      })

      // Save the database, close it and open it again. Opening a database that is not linked to a reference
      // manager asks whether to link one, unless the database is set not to ask; a transient database made
      // with a library type chosen but never linked asks every time. That question is expected when it is
      // due and then cleared, so that the steps expecting no popup do not see it. Before the change, the
      // vertical tab made writing the database's settings fail after the record files were written, so the
      // save reported an error.

      .thenRunAfterDelay(() ->
      {
        assertEquals(0, PopupRobot.getInvocationCount(), "A popup was raised before the database was saved: " + PopupRobot.getLastMessage());

        FilePath hdbPath = db.getHdbPath();
        boolean refMgrQuestionDue = (db.bibLibraryIsLinked() == false) && db.prefs.getBoolean(PrefKey.NOTIFY_USER_NOT_LINKED, true);

        assertTrue(ui.saveAllToXML(true, false, false, false), "The database was not saved.");
        savedToDisk[0] = true;

        assertTrue(ui.close(false), "The database did not close.");

        ui.openDB(hdbPath);

        assertTrue(db.isOnline(), "The database did not open again.");

        if (refMgrQuestionDue)
        {
          assertEquals(1, PopupRobot.getInvocationCount(), "Saving, closing and opening the database should raise one popup, the reference manager question; the last was: " + PopupRobot.getLastMessage());
          assertTrue(String.valueOf(PopupRobot.getLastMessage()).contains("not currently integrated with a reference manager"),
                     "Opening the database again did not ask whether to link a reference manager; the popup was: " + PopupRobot.getLastMessage());

          PopupRobot.clear();
        }
        else
          assertEquals(0, PopupRobot.getInvocationCount(), "Saving, closing and opening the database raised a popup: " + PopupRobot.getLastMessage());
      })

      // The favorite read back from the database's settings has the cells it was saved with, except that
      // U+FFFD stands for the vertical tab, as it does in the charlie work's name, read back from the record
      // files, so the operand still names the work; reopen it

      .setDelayMS(2000)

      .thenRunAfterDelay(() ->
      {
        QueryFavorite fav = findFavorite(reloadedFavName);

        assertNotNull(fav, "The favorite is not in the Favorites menu after the database was opened again.");
        assertEquals(savedFavCells.stream().map(desc -> desc.replace('\u000B', '\uFFFD')).toList(), cellDescriptions(fav),
                     "The favorite's cells read back from the database's settings differ from those it was saved with.");
        assertEquals(workPrefix + " charlie\uFFFDsubtitle", db.works.getByID(charlieID).name(), "The charlie work's name was not read back with U+FFFD for its vertical tab.");
        assertEquals(reloadedFavLogic, fav.customLogic, "The favorite's custom logic was not read back.");

        reloadedTab[0] = newTab(fav::fire);
      })

      .setDelayMS(400)

      // Every reopened cell matches the saved one, and the custom expression combines the rows

      .thenRunAfterDelay(() ->
      {
        assertTestRows(reloadedTab[0], reloadedRows, "tab the reloaded favorite reopens in");
        assertSame(reloadedTab[0].btnCustom, reloadedTab[0].tgLogic.getSelectedToggle(), "Custom logic is not selected in the tab the reloaded favorite reopens in.");
        assertEquals(reloadedFavLogic, reloadedTab[0].tfCustomLogic.getText(), "Wrong custom logic in the tab the reloaded favorite reopens in.");
      })

      // Run it: each row finds its own record, the alpha work by its title, the bravo work by its author
      // Lima, and Mike as the author of the charlie work

      .thenRunAfterDelay(() -> assertRunFinds(reloadedTab[0], "The reloaded favorite", db.works.getByID(alphaID), db.works.getByID(bravoID), db.persons.getByID(mikeID)))

      // Row numbers: a tab with four rows, each finding one work by its title, combined by a custom
      // expression naming the alpha and charlie rows. The table's columns cannot be sorted, since sorting
      // would reorder the rows without renumbering them.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = numberedTab[0] = openTestTab();

        assertTrue(ctrlr.tvFields.getColumns().stream().noneMatch(TableColumn::isSortable), "A column of the query rows table can be sorted.");

        ctrlr.setUpTestRows(numberedRows);
        ctrlr.tfCustomLogic.setText("1 or 3");
        ctrlr.tgLogic.selectToggle(ctrlr.btnCustom);
      })

      // Remove the second row through its "Remove this row" menu item. The rows after it are renumbered, and
      // the expression's 3 becomes 2, so it still names the alpha and charlie rows and finds those works.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = numberedTab[0];

        ctrlr.removeRowWithMenuItem(ctrlr.htFields.getRow(1));

        assertRowTextsAndNumbers(ctrlr, List.of("favorite test alpha", "favorite test charlie", "favorite test delta"), "after the second row was removed");
        assertEquals("1 or 2", ctrlr.tfCustomLogic.getText(), "The custom expression was not renumbered after the second row was removed.");
        assertSame(ctrlr.btnCustom, ctrlr.tgLogic.getSelectedToggle(), "Custom logic is no longer selected after the second row was removed.");

        assertRunFinds(ctrlr, "\"1 or 2\", after the second row was removed,", db.works.getByID(alphaID), db.works.getByID(charlieID));
      })

      // No popup so far; the next popup expectation clears the record of any earlier one

      .thenExpectLackOfPopupAfterDelay()

      // The charlie row, now the second, cannot be removed while the expression refers to it

      .thenRunAfterDelay(() -> numberedTab[0].removeRowWithMenuItem(numberedTab[0].htFields.getRow(1)))

      .thenExpectPopupAfterDelay("Row 2 cannot be removed because the custom logic expression refers to it.\n" +
                                 "Take it out of the expression, then remove the row.", AlertType.ERROR)

      .thenRunAfterDelay(() ->
      {
        assertRowTextsAndNumbers(numberedTab[0], List.of("favorite test alpha", "favorite test charlie", "favorite test delta"), "after removing the second row was refused");
        assertEquals("1 or 2", numberedTab[0].tfCustomLogic.getText(), "The custom expression changed when removing a row it refers to was refused.");
      })

      // With the expression naming only the alpha row, remove the delta and charlie rows. The alpha row, left
      // on its own, cannot be removed, and its list of query types offers Report again.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = numberedTab[0];

        ctrlr.tfCustomLogic.setText("1");
        ctrlr.removeRowWithMenuItem(ctrlr.htFields.getRow(2));
        ctrlr.removeRowWithMenuItem(ctrlr.htFields.getRow(1));

        assertRowTextsAndNumbers(ctrlr, List.of("favorite test alpha"), "after the delta and charlie rows were removed");
        assertEquals("1", ctrlr.tfCustomLogic.getText(), "The custom expression changed when rows it does not refer to were removed.");

        HyperTableRow onlyRow = ctrlr.htFields.getRow(0);
        VariablePopulator queryTypePopulator = onlyRow.getPopulator(QUERY_TYPE_COL_NDX);

        ctrlr.assertRemoveRowHidden(onlyRow, "the only row");
        assertNotNull(queryTypePopulator.getChoiceByID(onlyRow, qtReport.getCode()), "Report is not offered as the query type of the row left on its own.");
      })

      // Make the row a report: a report row cannot be removed either

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = numberedTab[0];
        HyperTableRow onlyRow = ctrlr.htFields.getRow(0);

        ctrlr.disableAutoShowDropdownList = true;
        ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, onlyRow, qtReport.getCode());
        ctrlr.disableAutoShowDropdownList = false;

        assertEquals(qtReport.getCode(), onlyRow.getID(QUERY_TYPE_COL_NDX), "The row's query type could not be set to Report.");

        ctrlr.assertRemoveRowHidden(onlyRow, "a report row");
      })

      // Mention queries while the mentions index is rebuilding: the alpha work's description mentions the
      // delta work by its search key

      .thenRunAfterDelay(() ->
      {
        HDT_Work delta = db.works.getByID(deltaID);

        assertDoesNotThrow(() -> delta.setSearchKey(deltaSearchKey, false));
        db.works.getByID(alphaID).getMainText().setHtml("A reply to " + deltaSearchKey);
      })

      // Search for descriptions mentioning the delta work the way the main window's command does, starting
      // a rebuild of the index first. The search must wait for the rebuild, and find the alpha work.

      .thenRunAfterDelay(() ->
      {
        db.rebuildMentions();
        assertTrue(db.reindexingMentioners(), "The mentions index was not rebuilding when the search started.");

        assertTrue(ui.showSearch(true, qtAllRecords, QUERY_LINKING_TO_RECORD, null, new GenericNonRecordHTC("", hdtWork), new RecordHTC(db.works.getByID(deltaID), ""), "Mentions test"),
                   "The search for descriptions mentioning the delta work did not run.");

        mentionsTab[0] = ui.queryHyperTab().curQueryCtrlr();

        assertFound(mentionsTab[0], "The search started during a rebuild", db.works.getByID(alphaID));
      })

      // Cancel the wait during another rebuild: the search does not run, and the rebuild goes on. A cancel
      // that stopped the rebuild would leave the index incomplete, with nothing left to finish it.

      .thenRunAfterDelay(() ->
      {
        db.rebuildMentions();
        assertTrue(db.reindexingMentioners(), "The mentions index was not rebuilding when the search started.");

        PopupRobot.setCancelNextProgressDialog(true);

        assertFalse(mentionsTab[0].btnExecuteClick(false), "The search ran although the wait for the mentions index was cancelled.");
        assertTrue(db.reindexingMentioners(), "Cancelling the wait for the mentions index stopped its rebuild.");
      })

      // The next search waits for that rebuild if it is still going, and finds the alpha work

      .thenRunAfterDelay(() -> assertRunFinds(mentionsTab[0], "The search after the rebuild finished", db.works.getByID(alphaID)))

      // Operand wiring, in a tab of its own, one row at a time, each cell chosen through the same change
      // handlers as a user's choice: what each operand offers, which operator is preselected, which
      // operands are cleared when an earlier one changes, which queries are kept when the row's query
      // type changes, and which operand's dropdown list opens next. An operand given records without the
      // query saying it holds records shows internal error 90232, which the check for popups at the end
      // catches.

      // "list all records" takes no operands, and is kept when the query type changes

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0] = openTestTab();
        ctrlr.disableAutoShowDropdownList = true;  // No dropdown list opens as the steps choose cells, until the steps that check which one opens

        HyperTableRow row = ctrlr.newWiringRow(qtWorks, QUERY_LIST_ALL);

        ctrlr.assertNoOperands(row, 1, "\"list all records\"");

        ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, row, qtPersons.getCode());

        assertEquals(QUERY_LIST_ALL, row.getID(QUERY_COL_NDX), "\"list all records\" was cleared when the query type changed.");
      })

      // The three queries that take free text in operand 1 have no other operand, and keep the query and
      // the text when the query type changes

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        for (int queryID : List.of(QUERY_WITH_NAME_CONTAINING, QUERY_ANY_FIELD_CONTAINS, QUERY_MATCHING_STRING))
        {
          HyperTableRow row = ctrlr.newWiringRow(qtWorks, queryID);
          String desc = '"' + row.getText(QUERY_COL_NDX) + '"';

          assertFalse(ctrlr.isRestricted(row, OPERAND_1_COL_NDX), desc + ": operand 1 does not take free text.");
          ctrlr.assertNoOperands(row, 2, desc);

          row.setCellValue(OPERAND_1_COL_NDX, new GenericNonRecordHTC("favorite test", hdtNone));
          ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, row, qtPersons.getCode());

          assertEquals(queryID        , row.getID  (QUERY_COL_NDX)    , desc + " was cleared when the query type changed.");
          assertEquals("favorite test", row.getText(OPERAND_1_COL_NDX), desc + ": operand 1 was cleared when the query type changed.");
        }
      })

      // "with any text that would link to this record": operand 1 offers record types and operand 2 the
      // records of the type chosen, and changing operand 1 clears operand 2. The query and both operands are
      // kept when the query type changes. "show specified record", of the same shape, is cleared instead.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        List<HDT_Person> people = List.of(db.persons.getByID(limaID), db.persons.getByID(mikeID));
        HDT_Work alpha = db.works.getByID(alphaID);

        HyperTableRow row = ctrlr.newWiringRow(qtAllRecords, QUERY_MATCHING_RECORD);
        String desc = '"' + row.getText(QUERY_COL_NDX) + '"';

        ctrlr.assertOffersRecordTypes(row, OPERAND_1_COL_NDX, desc + ", operand 1,");

        ctrlr.htFields.selectType(OPERAND_1_COL_NDX, row, hdtPerson);
        ctrlr.assertOffersRecords(row, OPERAND_2_COL_NDX, hdtPerson, people, desc + ", operand 2 for people,");

        ctrlr.htFields.selectID(OPERAND_2_COL_NDX, row, limaID);
        ctrlr.htFields.selectType(OPERAND_1_COL_NDX, row, hdtWork);

        assertEquals("", row.getText(OPERAND_2_COL_NDX), desc + ": operand 2 was not cleared when operand 1 changed.");
        ctrlr.assertOffersRecords(row, OPERAND_2_COL_NDX, hdtWork, List.of(alpha), desc + ", operand 2 for works,");

        ctrlr.htFields.selectID(OPERAND_2_COL_NDX, row, alphaID);
        ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, row, qtWorks.getCode());

        assertEquals(QUERY_MATCHING_RECORD, row.getID(QUERY_COL_NDX)                   , desc + " was cleared when the query type changed.");
        assertEquals(hdtWork              , getCellType(row.getCell(OPERAND_1_COL_NDX)), desc + ": operand 1 was cleared when the query type changed.");
        assertEquals(alphaID              , row.getID(OPERAND_2_COL_NDX)               , desc + ": operand 2 was cleared when the query type changed.");

        row = ctrlr.newWiringRow(qtAllRecords, QUERY_RECORD_EQUALS);

        ctrlr.htFields.selectType(OPERAND_1_COL_NDX , row, hdtPerson);
        ctrlr.htFields.selectID  (OPERAND_2_COL_NDX , row, limaID);
        ctrlr.htFields.selectID  (QUERY_TYPE_COL_NDX, row, qtPersons.getCode());

        assertEquals(-1, row.getID(QUERY_COL_NDX), "\"show specified record\" was kept when the query type changed.");
        ctrlr.assertNoOperands(row, 1, "\"show specified record\" after the query type changed");
      })

      // "with any text that would link to this work or its child works" offers works in operand 1, and
      // "record type equals" record types; neither has a second operand

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        HyperTableRow row = ctrlr.newWiringRow(qtAllRecords, QUERY_MATCHING_WORK_OR_SUBWORKS);
        String desc = '"' + row.getText(QUERY_COL_NDX) + '"';

        ctrlr.assertOffersRecords(row, OPERAND_1_COL_NDX, hdtWork, List.of(db.works.getByID(alphaID)), desc + ", operand 1,");
        ctrlr.assertNoOperands(row, 2, desc);

        row = ctrlr.newWiringRow(qtAllRecords, QUERY_RECORD_TYPE);
        desc = '"' + row.getText(QUERY_COL_NDX) + '"';

        ctrlr.assertOffersRecordTypes(row, OPERAND_1_COL_NDX, desc + ", operand 1,");
        ctrlr.assertNoOperands(row, 2, desc);
      })

      // "where field" for works: operand 1 offers the work fields. A text field offers the text operators,
      // with "Contains text" preselected and free text in operand 3; an operator that takes no value leaves
      // operand 3 closed. Authors offer the record operators, with "Is or includes record" preselected and
      // people in operand 3. Choosing another field clears operand 3, and changing the query type clears
      // the query and its operands.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        List<HDT_Person> people = List.of(db.persons.getByID(limaID), db.persons.getByID(mikeID));

        List<String> textOperators   = List.of("Is exactly"           , "Is not"         , "Contains text", "Doesn't contain text", "Is empty", "Is not empty"),
                     recordOperators = List.of("Is or includes record", "Excludes record", "Contains text", "Doesn't contain text", "Is empty", "Is not empty");

        HyperTableRow row = ctrlr.newWiringRow(qtWorks, QUERY_WHERE_FIELD);
        List<Integer> fieldIDs = ctrlr.choiceIDs(row, OPERAND_1_COL_NDX);

        assertTrue(fieldIDs.containsAll(List.of(tagTitle.num, tagAuthor.num)) && (fieldIDs.contains(tagParentFolder.num) == false),
                   "Operand 1 of \"where field\" for works offers the wrong fields.");

        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagTitle.num);

        assertEquals(textOperators     , ctrlr.choiceTexts(row, OPERAND_2_COL_NDX), "Wrong operators for Title.");
        assertEquals(itemOpContain.favID, row.getID(OPERAND_2_COL_NDX)            , "\"Contains text\" was not preselected for Title.");
        assertFalse(ctrlr.isRestricted(row, OPERAND_3_COL_NDX), "Operand 3 does not take free text for Title contains.");

        ctrlr.htFields.selectID(OPERAND_2_COL_NDX, row, itemOpEmpty.favID);
        ctrlr.assertNoOperands(row, 3, "Title is empty");

        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagAuthor.num);

        assertEquals(recordOperators    , ctrlr.choiceTexts(row, OPERAND_2_COL_NDX), "Wrong operators for Authors.");
        assertEquals(itemOpEqualTo.favID, row.getID(OPERAND_2_COL_NDX)             , "\"Is or includes record\" was not preselected for Authors.");
        ctrlr.assertOffersRecords(row, OPERAND_3_COL_NDX, hdtPerson, people, "Operand 3 for Authors");

        ctrlr.htFields.selectID(OPERAND_3_COL_NDX, row, limaID);
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagTitle.num);

        assertEquals(itemOpContain.favID, row.getID(OPERAND_2_COL_NDX), "\"Contains text\" was not preselected when the field changed back to Title.");
        assertEquals("", row.getText(OPERAND_3_COL_NDX), "Operand 3 was not cleared when the field changed.");
        assertFalse(ctrlr.isRestricted(row, OPERAND_3_COL_NDX), "Operand 3 still offers people after the field changed to Title.");

        ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, row, qtPersons.getCode());

        assertEquals(-1, row.getID(QUERY_COL_NDX), "\"where field\" was kept when the query type changed.");
        ctrlr.assertNoOperands(row, 1, "\"where field\" after the query type changed");
      })

      // "where field" on a true/false field offers only "Is true" and "Is false", preselects neither, and
      // takes no value; on a true/false/unset field it also offers the empty operators

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        HyperTableRow row = ctrlr.newWiringRow(qtFiles, QUERY_WHERE_FIELD);
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagAnnotated.num);

        assertEquals(List.of("Is true", "Is false"), ctrlr.choiceTexts(row, OPERAND_2_COL_NDX), "Wrong operators for a misc. file's Annotated field.");
        assertEquals("", row.getText(OPERAND_2_COL_NDX), "An operator was preselected for a misc. file's Annotated field.");

        ctrlr.htFields.selectID(OPERAND_2_COL_NDX, row, itemOpTrue.favID);
        ctrlr.assertNoOperands(row, 3, "Annotated is true");

        row = ctrlr.newWiringRow(qtArguments, QUERY_WHERE_FIELD);
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagIsArgument.num);

        assertEquals(List.of("Is true", "Is false", "Is empty", "Is not empty"), ctrlr.choiceTexts(row, OPERAND_2_COL_NDX), "Wrong operators for an argument's true/false/unset field.");
      })

      // "where set of records related by being" for people: operand 1 offers the relations whose object is a
      // person; a relation offers the record operators, with "Is or includes record" preselected and the
      // relation's subjects (works, for authors of works) in operand 3

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        HyperTableRow row = ctrlr.newWiringRow(qtPersons, QUERY_WHERE_RELATIVE);

        assertTrue(ctrlr.choiceIDs(row, OPERAND_1_COL_NDX).contains(RelationType.rtAuthorOfWork.getCode()), "Operand 1 of \"where set of records related by being\" for people does not offer authors of works.");

        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, RelationType.rtAuthorOfWork.getCode());

        assertEquals(List.of("Is or includes record", "Excludes record", "Contains text", "Doesn't contain text", "Is empty", "Is not empty"),
                     ctrlr.choiceTexts(row, OPERAND_2_COL_NDX), "Wrong operators for the authors of works relation.");
        assertEquals(itemOpEqualTo.favID, row.getID(OPERAND_2_COL_NDX), "\"Is or includes record\" was not preselected for the authors of works relation.");
        ctrlr.assertOffersRecords(row, OPERAND_3_COL_NDX, hdtWork, List.of(db.works.getByID(alphaID)), "Operand 3 for the authors of works relation");
      })

      // "where key works": operand 1 offers its operators, with none preselected. "Include record" offers
      // works and misc. files in operand 2, and records of the type chosen in operand 3; "Empty" takes no
      // other operand. "where displayed records" offers the types of record a description can display.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        HyperTableRow row = ctrlr.newWiringRow(qtAllRecords, QUERY_WHERE_KEY_WORKS);

        assertEquals(List.of("Include record", "Exclude record", "Empty", "Not empty"), ctrlr.choiceTexts(row, OPERAND_1_COL_NDX), "Wrong operators for \"where key works\".");
        assertEquals("", row.getText(OPERAND_1_COL_NDX), "An operator was preselected for \"where key works\".");

        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, itemOpEqualTo.favID);
        assertEquals(Set.of(hdtWork, hdtMiscFile), Set.copyOf(ctrlr.choiceTypes(row, OPERAND_2_COL_NDX)), "Wrong record types for \"where key works\" include record.");

        ctrlr.htFields.selectType(OPERAND_2_COL_NDX, row, hdtWork);
        ctrlr.assertOffersRecords(row, OPERAND_3_COL_NDX, hdtWork, List.of(db.works.getByID(alphaID)), "Operand 3 for \"where key works\" include work");

        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, itemOpEmpty.favID);
        ctrlr.assertNoOperands(row, 2, "\"where key works\" empty");

        row = ctrlr.newWiringRow(qtAllRecords, QUERY_WHERE_DISPLAYED_RECORDS);
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, itemOpEqualTo.favID);

        assertEquals(Set.copyOf(MainTextCtrlr.displayedTypesStream().toList()), Set.copyOf(ctrlr.choiceTypes(row, OPERAND_2_COL_NDX)), "Wrong record types for \"where displayed records\" include record.");
      })

      // Clearing operand 1 of "where field" or "where set of records related by being" leaves its list of
      // fields or relations as it was, and clears operand 2 and its list of operators. Both are checked
      // before the step fails, so its message names every problem. Before the change, clearing operand 1
      // emptied its own list instead of operand 2's, so no field or relation could be chosen again until
      // the query was, and operand 2 still offered the previous field's operators.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        List<String> problems = new ArrayList<>();

        ctrlr.checkClearingOperand1(qtWorks  , QUERY_WHERE_FIELD   , tagTitle.num                         , problems);
        ctrlr.checkClearingOperand1(qtPersons, QUERY_WHERE_RELATIVE, RelationType.rtAuthorOfWork.getCode(), problems);

        assertEquals(List.of(), problems, "Clearing operand 1 left the wrong operands.");
      })

      // Choosing an operand's value opens the dropdown list of the next operand, and clearing the value
      // opens none. A list opens after a delay, so each step checks what the step before it opened. Before
      // the change, clearing operand 1 of "where field" opened operand 2's list, and clearing operand 2 of
      // "where key works" after "Include record" opened operand 3's.

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        HyperTableRow row = ctrlr.newWiringRow(qtWorks, QUERY_WHERE_FIELD);

        ctrlr.disableAutoShowDropdownList = false;
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, tagTitle.num);  // "Contains text" is preselected, so operand 3 opens
      })

      .thenRunAfterDelay(() -> assertEquals(OPERAND_3_COL_NDX, wiringTab[0].editingColNdx(), "Choosing Title for \"where field\" did not open operand 3."))

      .thenRun(() -> wiringTab[0].htFields.cancelEditing())

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        assertEquals(-1, ctrlr.editingColNdx(), "Operand 3 of \"where field\" was still open after editing was cancelled.");
        ctrlr.htFields.getRow(0).setCellValue(OPERAND_1_COL_NDX, "", hdtNone);
      })

      .thenRunAfterDelay(() -> assertEquals(-1, wiringTab[0].editingColNdx(), "Clearing operand 1 of \"where field\" opened a dropdown list."))

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        ctrlr.disableAutoShowDropdownList = true;

        HyperTableRow row = ctrlr.newWiringRow(qtAllRecords, QUERY_WHERE_KEY_WORKS);
        ctrlr.htFields.selectID(OPERAND_1_COL_NDX, row, itemOpEqualTo.favID);

        ctrlr.disableAutoShowDropdownList = false;
        ctrlr.htFields.selectType(OPERAND_2_COL_NDX, row, hdtWork);  // Operand 3 opens, offering works
      })

      .thenRunAfterDelay(() -> assertEquals(OPERAND_3_COL_NDX, wiringTab[0].editingColNdx(), "Choosing works for \"where key works\" did not open operand 3."))

      .thenRun(() -> wiringTab[0].htFields.cancelEditing())

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];

        assertEquals(-1, ctrlr.editingColNdx(), "Operand 3 of \"where key works\" was still open after editing was cancelled.");
        ctrlr.htFields.getRow(0).setCellValue(OPERAND_2_COL_NDX, "", hdtNone);
      })

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = wiringTab[0];
        ctrlr.disableAutoShowDropdownList = true;

        assertEquals(-1, ctrlr.editingColNdx(), "Clearing operand 2 of \"where key works\" opened a dropdown list.");
      })

      // The main window's search commands, each started the way the user starts it. Each opens a query tab
      // with one row, captioned with the text searched for. The bravo work and Lima get a made-up word in
      // their descriptions, so that a search for it can find nothing else.

      .thenRunAfterDelay(() ->
      {
        db.works  .getByID(bravoID).getMainText().setHtml("A note on " + entryToken);
        db.persons.getByID(limaID ).getMainText().setHtml("A note on " + entryToken);

        ui.goToRecord(db.works.getByID(deltaID), false);
      })

      // In its all-fields mode, Enter in the search box for all records searches every field of every record:
      // the delta work's search key finds the delta work, and the alpha work, whose description mentions it

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = newTab(() ->
        {
          ui.typeInOmniSearchBoxForTesting(OmniSearchMode.allFields, deltaSearchKey);
          ui.pressEnterInOmniSearchBoxForTesting();
        });

        searchTabs.add(ctrlr);

        assertTextSearchTab(ctrlr, "Enter in the all-fields search box", qtAllRecords, QUERY_ANY_FIELD_CONTAINS, deltaSearchKey,
                            db.works.getByID(alphaID), db.works.getByID(deltaID));
      })

      // In its find-as-you-type mode, the search box lists the records matching what is typed and highlights
      // the first. The delta work's full name matches it exactly, which puts it first.

      .thenRunAfterDelay(() -> ui.typeInOmniSearchBoxForTesting(OmniSearchMode.asYouType, workPrefix + " delta"))

      // Enter then goes to the highlighted record, and opens no query tab. If the list had not filled in by
      // then, Enter would search every field instead, and the main window would show the Queries tab.

      .setDelayMS(2000)

      .thenRunAfterDelay(ui::pressEnterInOmniSearchBoxForTesting)

      .setDelayMS(400)

      .thenRunAfterDelay(() ->
      {
        assertEquals(workTabEnum, ui.activeTabEnum(), "Enter in the find-as-you-type search box did not go to the Works tab.");
        assertSame(db.works.getByID(deltaID), ui.activeRecord(), "Enter in the find-as-you-type search box did not go to the highlighted record.");
        assertSame(searchTabs.getLast(), ui.queryHyperTab().curQueryCtrlr(), "Enter in the find-as-you-type search box opened a query tab.");
      })

      // The made-up word is only in descriptions, which the list of matches does not search, so nothing is
      // highlighted. Enter then searches every field of every record, and finds the bravo work and Lima.

      .thenRunAfterDelay(() -> ui.typeInOmniSearchBoxForTesting(OmniSearchMode.asYouType, entryToken))

      .setDelayMS(2000)

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = newTab(ui::pressEnterInOmniSearchBoxForTesting);
        searchTabs.add(ctrlr);

        assertTextSearchTab(ctrlr, "Enter in the find-as-you-type search box with nothing highlighted", qtAllRecords, QUERY_ANY_FIELD_CONTAINS, entryToken,
                            db.works.getByID(bravoID), db.persons.getByID(limaID));
      })

      .setDelayMS(400)

      // "Find records with name containing this text" from the search button's menu, with the search box for
      // all records showing, finds the four works and the two people

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = newTab(() -> ui.findFromSearchBoxForTesting(hdtNone, "favorite test", true));
        searchTabs.add(ctrlr);

        assertTextSearchTab(ctrlr, "Finding records by name from the search box for all records", qtAllRecords, QUERY_WITH_NAME_CONTAINING, "favorite test",
                            db.works.getByID(alphaID), db.works.getByID(bravoID), db.works.getByID(charlieID), db.works.getByID(deltaID),
                            db.persons.getByID(limaID), db.persons.getByID(mikeID));
      })

      // With the search box for works showing, "Find records with any field containing this text" searches
      // only works, so it finds the bravo work and not Lima

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = newTab(() -> ui.findFromSearchBoxForTesting(hdtWork, entryToken, false));
        searchTabs.add(ctrlr);

        assertTextSearchTab(ctrlr, "Finding works by any field from the search box for works", qtWorks, QUERY_ANY_FIELD_CONTAINS, entryToken,
                            db.works.getByID(bravoID));
      })

      // "Find records with name containing this text" for works goes to the work when it finds only one, and
      // leaves the query tab open

      .thenRunAfterDelay(() -> searchTabs.add(newTab(() -> ui.findFromSearchBoxForTesting(hdtWork, "favorite test alpha", true))))

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = searchTabs.getLast();
        String desc = "Finding works by name from the search box for works, with one found";

        assertEquals(workTabEnum, ui.activeTabEnum(), desc + ", did not go to the Works tab.");
        assertSame(db.works.getByID(alphaID), ui.activeRecord(), desc + ", did not go to the work found.");
        assertTrue(ctrlr.tabPane.getTabs().contains(ctrlr.getTab()), desc + ", closed the query tab.");

        assertTextSearchTab(ctrlr, desc, qtWorks, QUERY_WITH_NAME_CONTAINING, "favorite test alpha", db.works.getByID(alphaID));
      })

      // When it finds none (the made-up word is in no work's name), it closes the query tab, goes back to the
      // record the main window showed, and says on the status line what it searched for

      .thenRunAfterDelay(() -> searchTabs.add(newTab(() -> ui.findFromSearchBoxForTesting(hdtWork, entryToken, true))))

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = searchTabs.getLast();
        String desc = "Finding works by name from the search box for works, with none found";

        assertFalse(ctrlr.tabPane.getTabs().contains(ctrlr.getTab()), desc + ", left the query tab open.");
        assertEquals(workTabEnum, ui.activeTabEnum(), desc + ", did not go back to the Works tab.");
        assertSame(db.works.getByID(alphaID), ui.activeRecord(), desc + ", did not go back to the alpha work.");
        assertEquals("No results: Searched Work records for \"" + entryToken + '"', ui.lblStatus.getText(), desc + ", left the wrong status line.");
      })

      // When it finds several, the main window stays on the query tab

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr ctrlr = newTab(() -> ui.findFromSearchBoxForTesting(hdtWork, "favorite test", true));
        searchTabs.add(ctrlr);

        assertTextSearchTab(ctrlr, "Finding works by name from the search box for works, with several found", qtWorks, QUERY_WITH_NAME_CONTAINING, "favorite test",
                            db.works.getByID(alphaID), db.works.getByID(bravoID), db.works.getByID(charlieID), db.works.getByID(deltaID));
      })

      .thenRunAfterDelay(() ->
      {
        assertEquals(queryTabEnum, ui.activeTabEnum(), "Finding works by name from the search box for works, with several found, left the Queries tab.");
        assertSame(searchTabs.getLast(), ui.queryHyperTab().curQueryCtrlr(), "Finding works by name from the search box for works, with several found, left its query tab.");

        ui.goToRecord(db.works.getByID(deltaID), false);  // For the next step
      })

      // The Mentions button searches for records with any text that would link to the record shown: on the
      // delta work, it finds the alpha work, whose description mentions the delta work

      .thenRunAfterDelay(() ->
      {
        HDT_Work delta = db.works.getByID(deltaID);
        QueryCtrlr ctrlr = newTab(ui::clickMentionsButton);
        searchTabs.add(ctrlr);

        String desc = "The Mentions button on the delta work";
        HyperTableRow row = assertSearchTab(ctrlr, desc, qtAllRecords, QUERY_MATCHING_RECORD, "Mentions: " + delta.defaultCellText(), db.works.getByID(alphaID));

        assertEquals(hdtWork, getCellType(row.getCell(OPERAND_1_COL_NDX)), desc + ": wrong record type in operand 1.");
        assertEquals(deltaID, row.getID(OPERAND_2_COL_NDX)               , desc + ": operand 2 is not the delta work.");

        ui.goToRecord(db.works.getByID(bravoID), false);  // For the next step
      })

      // On a record nothing mentions, the Mentions button closes its query tab, goes back to the record and
      // says so on the status line

      .thenRunAfterDelay(() ->
      {
        HDT_Work bravo = db.works.getByID(bravoID);
        TabPane queryTabPane = searchTabs.getLast().tabPane;
        int tabCount = queryTabPane.getTabs().size();
        String desc = "The Mentions button on a record nothing mentions";

        ui.clickMentionsButton();

        assertEquals(tabCount, queryTabPane.getTabs().size(), desc + " left a query tab open.");
        assertEquals(workTabEnum, ui.activeTabEnum(), desc + " did not go back to the Works tab.");
        assertSame(bravo, ui.activeRecord(), desc + " did not go back to the record.");
        assertEquals("No mentioners: work \"" + bravo.defaultCellText() + '"', ui.lblStatus.getText(), desc + " left the wrong status line.");
      })

      .thenExpectLackOfPopupAfterDelay()

      // The main window's Delete command on a person who is one of the authors of works. Its confirmation says
      // how many works the person's name will remain in. Mike becomes an editor of the delta work too, so that he has
      // two works, and a role in one of them. Answering No leaves him a person record and an author of both.

      .thenRunAfterDelay(() ->
      {
        HDT_Work delta = db.works.getByID(deltaID);
        HDT_Person person = db.persons.getByID(mikeID);

        delta.getAuthors().add(person);
        delta.setPersonRoles(person, Roles.EDITOR);

        assertEquals("This person is listed among the authors of 2 works.\n" +
                     "The person's name will remain in each work's list of authors, without a person record.\n\n" +
                     "Are you sure you want to delete this record?", deletePersonWithConfirmation(person, false), "Wrong confirmation for deleting Mike.");

        assertSame(person, db.persons.getByID(mikeID), "Answering No deleted Mike.");
        assertTrue(db.works.getByID(charlieID).getAuthors().containsPerson(person), "Answering No took Mike out of the charlie work's authors.");
        assertTrue(delta.getAuthors().containsPerson(person), "Answering No took Mike out of the delta work's authors.");
      })

      // Answering Yes deletes Mike, and each of his works keeps his name, as an author without a person record,
      // with the role he had in it

      .thenRunAfterDelay(() ->
      {
        HDT_Person person = db.persons.getByID(mikeID);
        PersonName name = person.getName();

        deletePersonWithConfirmation(person, true);

        assertNull(db.persons.getByID(mikeID), "Answering Yes did not delete Mike.");

        assertOnlyAuthorIsName(db.works.getByID(charlieID), "charlie", name, Roles.AUTHOR);
        assertOnlyAuthorIsName(db.works.getByID(deltaID  ), "delta"  , name, Roles.EDITOR);
      })

      // For a person with one work, the confirmation says the name will remain in that work's list of authors

      .thenRunAfterDelay(() ->
      {
        HDT_Person person = db.persons.getByID(limaID);
        PersonName name = person.getName();

        assertEquals("This person is listed among the authors of 1 work.\n" +
                     "The person's name will remain in that work's list of authors, without a person record.\n\n" +
                     "Are you sure you want to delete this record?", deletePersonWithConfirmation(person, true), "Wrong confirmation for deleting Lima.");

        assertNull(db.persons.getByID(limaID), "Answering Yes did not delete Lima.");

        assertOnlyAuthorIsName(db.works.getByID(bravoID), "bravo", name, Roles.AUTHOR);
      })

      .thenExpectLackOfPopupAfterDelay()

      .start();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The row's "Remove this row" context menu item, whether or not it is shown for the row */
  private MenuItemSchema<? extends HDT_Record, HyperTableRow> removeRowMenuItem(HyperTableRow row)
  {
    MenuItemSchema<? extends HDT_Record, HyperTableRow> schema = findFirst(htFields.getContextMenuSchemata(), _schema -> "Remove this row".equals(_schema.getCaption(row)));

    assertNotNull(schema, "The row has no \"Remove this row\" menu item.");

    return schema;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Removes the row through its "Remove this row" context menu item, running what a right-click and choosing the item runs. */
  private void removeRowWithMenuItem(HyperTableRow row)
  {
    MenuItemSchema<? extends HDT_Record, HyperTableRow> schema = removeRowMenuItem(row);

    assertTrue(schema.testWhetherToShow(row), "The \"Remove this row\" menu item is hidden for the row.");

    schema.doAction(row);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the row's "Remove this row" context menu item is not shown for it. */
  private void assertRemoveRowHidden(HyperTableRow row, String rowDesc)
  {
    assertFalse(removeRowMenuItem(row).testWhetherToShow(row), "The \"Remove this row\" menu item is shown for " + rowDesc + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Replaces this tab's rows with one, its query type and query chosen through the same change handlers as a user's choices. */
  private HyperTableRow newWiringRow(QueryType queryType, int queryID)
  {
    htFields.clear();

    HyperTableRow row = htFields.newDataRow();

    htFields.selectID(QUERY_TYPE_COL_NDX, row, queryType.getCode());
    htFields.selectID(QUERY_COL_NDX     , row, queryID);

    assertEquals(queryID, row.getID(QUERY_COL_NDX), "Query " + queryID + " is not offered for " + queryType.getCaption() + '.');

    return row;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The choices the column's dropdown list offers in the row */
  private List<? extends HyperTableCell> choices(HyperTableRow row, int colNdx) { return htFields.getPopulator(colNdx).populate(row, false); }

  private List<String>     choiceTexts(HyperTableRow row, int colNdx) { return choices(row, colNdx).stream().map(HyperTableCell::getCellText).toList(); }
  private List<Integer>    choiceIDs  (HyperTableRow row, int colNdx) { return choices(row, colNdx).stream().map(HyperTableCell::getCellID  ).toList(); }
  private List<RecordType> choiceTypes(HyperTableRow row, int colNdx) { return choices(row, colNdx).stream().map(HyperTableCell::getCellType).toList(); }

  /** Whether the operand column in the row takes only a choice from its list, not free text */
  private boolean isRestricted(HyperTableRow row, int colNdx) { return ((VariablePopulator) htFields.getPopulator(colNdx)).getRestricted(row); }

  /** The column of the cell being edited, its dropdown list open, or -1 when no cell is being edited */
  private int editingColNdx() { return nullSwitch(tvFields.getEditingCell(), -1, editingCell -> tvFields.getColumns().indexOf(editingCell.getTableColumn())); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the row's operands from the given one on are blank, offer no choices and do not open for editing. */
  private void assertNoOperands(HyperTableRow row, int firstOpNum, String desc)
  {
    Query<?> query = getQuery(row);

    for (int opNum = firstOpNum; opNum <= 3; opNum++)
    {
      int colNdx = opNum + QUERY_COL_NDX;

      assertEquals(""       , row.getText(colNdx)     , desc + ": operand " + opNum + " is not blank.");
      assertEquals(List.of(), choiceTexts(row, colNdx), desc + ": operand " + opNum + " offers choices.");

      if (query != null)
        assertFalse(queryHasOperand(query, getQueryType(row), opNum, row.getCell(OPERAND_1_COL_NDX), row.getCell(OPERAND_2_COL_NDX)), desc + ": operand " + opNum + " opens for editing.");
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the operand offers record types, people and works among them and hubs not. */
  private void assertOffersRecordTypes(HyperTableRow row, int colNdx, String desc)
  {
    List<RecordType> types = choiceTypes(row, colNdx);

    assertTrue(types.containsAll(List.of(hdtPerson, hdtWork)) && (types.contains(hdtHub) == false), desc + " offers the record types " + types + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the operand offers records of the given type and no others, the given records among them, besides a blank choice. */
  private void assertOffersRecords(HyperTableRow row, int colNdx, RecordType type, List<? extends HDT_Record> expected, String desc)
  {
    List<HDT_Record> records = choices(row, colNdx).stream().map(cell -> HyperTableCell.<HDT_Record>getRecord(cell)).filter(Objects::nonNull).toList();

    assertTrue(isRestricted(row, colNdx), desc + " takes free text.");
    assertTrue(records.containsAll(expected), desc + " does not offer " + expected.stream().map(HDT_Record::defaultCellText).toList() + '.');
    assertTrue(records.stream().allMatch(record -> record.getType() == type), desc + " offers records of other types than " + type + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Chooses the operand 1 choice with the given ID in a new row, then clears it the way deleting its text
   * does, and adds to the problems what went wrong: operand 1 should offer what it did before, and
   * operand 2 should be blank and offer nothing.
   */
  private void checkClearingOperand1(QueryType queryType, int queryID, int op1ID, List<String> problems)
  {
    HyperTableRow row = newWiringRow(queryType, queryID);
    String desc = '"' + row.getText(QUERY_COL_NDX) + "\" for " + queryType.getCaption();
    List<Integer> op1Choices = choiceIDs(row, OPERAND_1_COL_NDX);

    htFields.selectID(OPERAND_1_COL_NDX, row, op1ID);
    row.setCellValue(OPERAND_1_COL_NDX, "", hdtNone);

    if (choiceIDs(row, OPERAND_1_COL_NDX).equals(op1Choices) == false)
      problems.add(desc + ": operand 1 offers " + choiceTexts(row, OPERAND_1_COL_NDX).size() + " choices after it was cleared, not the " + op1Choices.size() + " it offered before.");

    if (row.getText(OPERAND_2_COL_NDX).isEmpty() == false)
      problems.add(desc + ": operand 2 still reads \"" + row.getText(OPERAND_2_COL_NDX) + "\".");

    if (choiceTexts(row, OPERAND_2_COL_NDX).isEmpty() == false)
      problems.add(desc + ": operand 2 still offers " + choiceTexts(row, OPERAND_2_COL_NDX) + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the tab's rows have the given texts as operand 3, in that order, and show the numbers 1, 2, 3 and so on. */
  private static void assertRowTextsAndNumbers(QueryCtrlr ctrlr, List<String> op3Texts, String when)
  {
    List<HyperTableRow> rows = ctrlr.htFields.dataRowStream().toList();

    assertEquals(op3Texts, rows.stream().map(row -> getCellText(row.getCell(OPERAND_3_COL_NDX))).toList(), "Wrong rows " + when + '.');

    for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
      assertEquals(String.valueOf(rowNdx + 1), rows.get(rowNdx).getText(ROW_NUMBER_COL_NDX), "Row " + (rowNdx + 1) + " shows the wrong number " + when + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Replaces this tab's rows with the test rows, set up through the same change handlers as a user's choices. */
  private void setUpTestRows(List<TestRow> testRows)
  {
    disableAutoShowDropdownList = true;
    htFields.clear();

    for (TestRow testRow : testRows)
    {
      HyperTableRow row = htFields.newDataRow();

      htFields.selectID(QUERY_TYPE_COL_NDX, row, testRow.queryType.getCode());
      htFields.selectID(QUERY_COL_NDX     , row, testRow.queryID);
      htFields.selectID(OPERAND_1_COL_NDX , row, testRow.op1ID);
      htFields.selectID(OPERAND_2_COL_NDX , row, testRow.operator.favID);

      if (testRow.op3ID > 0)
        htFields.selectID(OPERAND_3_COL_NDX, row, testRow.op3ID);
      else
        row.setCellValue(OPERAND_3_COL_NDX, new GenericNonRecordHTC(testRow.op3Text, hdtNone));
    }

    disableAutoShowDropdownList = false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asserts that the tab's rows are the test rows, cell by cell from the query type through operand 3,
   * and that no two rows share a query instance.
   */
  private static void assertTestRows(QueryCtrlr ctrlr, List<TestRow> testRows, String tabDesc)
  {
    List<HyperTableRow> rows = ctrlr.htFields.dataRowStream().toList();
    Set<Query<?>> queries = Collections.newSetFromMap(new IdentityHashMap<>());

    assertEquals(testRows.size(), rows.size(), "Wrong number of rows in the " + tabDesc + '.');

    for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
    {
      HyperTableRow row = rows.get(rowNdx);
      TestRow testRow = testRows.get(rowNdx);
      String inRow = " in row " + (rowNdx + 1) + " of the " + tabDesc + '.';

      assertEquals(testRow.queryType.getCode(), row.getID(QUERY_TYPE_COL_NDX), "Wrong query type"    + inRow);
      assertEquals(testRow.queryID            , row.getID(QUERY_COL_NDX)     , "Wrong query"         + inRow);
      assertEquals(testRow.op1ID              , row.getID(OPERAND_1_COL_NDX) , "Wrong first operand" + inRow);
      assertEquals(testRow.operator.favID     , row.getID(OPERAND_2_COL_NDX) , "Wrong operator"      + inRow);

      if (testRow.op3ID > 0)
        assertEquals(testRow.op3ID, row.getID(OPERAND_3_COL_NDX), "Wrong record in the third operand" + inRow);
      else
        assertEquals(testRow.op3Text, getCellText(row.getCell(OPERAND_3_COL_NDX)), "Wrong text in the third operand" + inRow);

      assertNotNull(getQuery(row), "No query instance" + inRow);

      queries.add(getQuery(row));
    }

    assertEquals(rows.size(), queries.size(), "Rows of the " + tabDesc + " share a query instance.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Runs the tab's query and asserts that it finds exactly the expected records. */
  private static void assertRunFinds(QueryCtrlr ctrlr, String queryDesc, HDT_Record... expected)
  {
    assertTrue(ctrlr.btnExecuteClick(false), queryDesc + " did not run.");

    assertFound(ctrlr, queryDesc, expected);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the tab's results are exactly the expected records. */
  private static void assertFound(QueryCtrlr ctrlr, String queryDesc, HDT_Record... expected)
  {
    Set<HDT_Record> found = new HashSet<>();

    ctrlr.results().forEach(resultRow -> found.add(resultRow.getRecord()));

    assertEquals(Set.of(expected), found, queryDesc + " found " + found.stream().map(HDT_Record::defaultCellText).sorted().toList() + '.');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asserts that the tab a main window command opened has one row, of the query type and query given, the
   * caption given and exactly the expected records as its results, and returns the row.
   */
  private static HyperTableRow assertSearchTab(QueryCtrlr ctrlr, String desc, QueryType queryType, int queryID, String caption, HDT_Record... expected)
  {
    assertEquals(1, ctrlr.htFields.dataRowCount(), desc + ": the query tab does not have one row.");

    HyperTableRow row = ctrlr.htFields.getRow(0);

    assertEquals(queryType.getCode(), row.getID(QUERY_TYPE_COL_NDX), desc + ": wrong query type.");
    assertEquals(queryID            , row.getID(QUERY_COL_NDX)     , desc + ": wrong query.");
    assertEquals(caption            , ctrlr.getTab().getText()     , desc + ": wrong tab caption.");

    assertFound(ctrlr, desc, expected);

    return row;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asserts that the tab a main window command opened to search for the text has one row, of the query type
   * and query given, with the text in operand 1 and as the tab's caption, and exactly the expected records
   * as its results.
   */
  private static void assertTextSearchTab(QueryCtrlr ctrlr, String desc, QueryType queryType, int queryID, String text, HDT_Record... expected)
  {
    HyperTableRow row = assertSearchTab(ctrlr, desc, queryType, queryID, text, expected);

    assertEquals(text, row.getText(OPERAND_1_COL_NDX), desc + ": wrong text in operand 1.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Runs the opener, which opens and selects a new query tab, and returns the new tab's controller. */
  private static QueryCtrlr newTab(Runnable opener)
  {
    QueryCtrlr previous = ui.queryHyperTab().curQueryCtrlr();

    opener.run();

    QueryCtrlr ctrlr = ui.queryHyperTab().curQueryCtrlr();

    assertNotNull(ctrlr, "No query tab was opened.");
    assertNotSame(previous, ctrlr, "No new query tab was opened.");

    return ctrlr;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Opens and selects a new query tab without filling in its rows: showSearch does that when doSearch is false. */
  private static QueryCtrlr openTestTab() { return newTab(() -> ui.showSearch(false, qtWorks, QUERY_WHERE_FIELD, null, null, null, "")); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Deletes the person through the main window's Delete command, answering its confirmation Yes or No,
   * asserts that the confirmation was the only popup, and returns its text below the record's type, name
   * and ID.
   */
  private static String deletePersonWithConfirmation(HDT_Person person, boolean answerYes)
  {
    PopupRobot.clear();
    PopupRobot.setDefaultResponse(answerYes ? mrYes : mrNo);

    try
    {
      ui.deleteRecord(person, true);
    }
    finally
    {
      PopupRobot.setDefaultResponse(mrOk);
    }

    String message = PopupRobot.getLastMessage();

    assertEquals(1, PopupRobot.getInvocationCount(), "Deleting a person should raise one popup, the confirmation; the last was: " + message);
    assertEquals(AlertType.CONFIRMATION, PopupRobot.getLastType(), "The popup was not a confirmation: " + message);

    PopupRobot.clear();

    return message.substring(message.indexOf("\n\n") + 2);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Asserts that the work's one author is the name given, with no person record, in the roles given. */
  private static void assertOnlyAuthorIsName(HDT_Work work, String workDesc, PersonName name, Roles roles)
  {
    List<RecordAuthor> authors = work.getAuthors().stream().toList();
    String desc = "The " + workDesc + " work";

    assertEquals(1, authors.size(), desc + " does not have one author.");

    RecordAuthor author = authors.getFirst();

    assertNull(author.getPerson(), desc + "'s author is still a person record.");
    assertTrue(name.sameAsWritten(author.getName()), desc + "'s author is \"" + author.getName().getLastFirst() + "\", not \"" + name.getLastFirst() + "\".");
    assertEquals(roles, author.getRoles(), desc + "'s author has the wrong roles.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The favorite in the Favorites menu with the given name, or null if there is none */
  private static QueryFavorite findFavorite(String name)
  {
    return findFirst(ui.mnuQueries.getItems(), item -> (item instanceof QueryFavorite queryFav) && queryFav.name.equals(name), item -> (QueryFavorite) item);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Each cell of the favorite's rows as the database's settings store it: its ID, record type and text */
  private static List<String> cellDescriptions(QueryFavorite fav)
  {
    return fav.rows.stream().flatMap(row -> Arrays.stream(row.cells)).map(cell -> getCellID(cell) + " " + getCellType(cell) + " \"" + getCellText(cell) + '"').toList();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

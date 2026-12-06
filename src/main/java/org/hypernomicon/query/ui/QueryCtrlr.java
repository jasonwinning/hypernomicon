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
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.view.cellValues.HyperTableCell.*;
import static org.hypernomicon.view.populators.Populator.CellValueType.*;
import static org.hypernomicon.view.wrappers.HyperTableColumn.HyperCtrlType.*;

import java.io.IOException;
import java.text.ParseException;
import java.util.*;
import java.util.function.Supplier;
import java.util.stream.IntStream;

import java.util.Map.Entry;

import org.hypernomicon.App;
import org.hypernomicon.HyperTask;
import org.hypernomicon.Const.TablePrefKey;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.records.*;
import org.hypernomicon.previewWindow.PreviewWindow;
import org.hypernomicon.query.Query;
import org.hypernomicon.query.Query.ItemOperator;
import org.hypernomicon.query.QueryType;
import org.hypernomicon.query.reports.ReportEngine;
import org.hypernomicon.query.reports.ReportTable;
import org.hypernomicon.query.sources.*;
import org.hypernomicon.testTools.FXTestSequencer;
import org.hypernomicon.view.HyperFavorites.QueryFavorite;
import org.hypernomicon.view.HyperFavorites.QueryRow;
import org.hypernomicon.view.cellValues.GenericNonRecordHTC;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.mainText.MainTextWrapper;
import org.hypernomicon.view.populators.*;
import org.hypernomicon.view.populators.QueryPopulator.QueryCell;
import org.hypernomicon.view.wrappers.*;
import org.hypernomicon.view.wrappers.OneTouchExpandableWrapper.CollapsedState;
import org.hypernomicon.util.PopupRobot;
import org.hypernomicon.util.boolEvaluator.BoolEvaluator;
import org.hypernomicon.util.boolEvaluator.BoolExpression;

import javafx.application.Platform;
import javafx.collections.FXCollections;
import javafx.concurrent.Worker.State;
import javafx.event.ActionEvent;
import javafx.event.EventHandler;
import javafx.fxml.FXML;
import javafx.fxml.FXMLLoader;
import javafx.geometry.Pos;
import javafx.scene.control.*;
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
                  inRecordMode = true,
                  searchLinkedRecords;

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
  public boolean getSearchLinkedRecords() { return searchLinkedRecords; }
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

        int op1ID = getCellID(cellVal); // This is the number corresponding to the Tag entered if this is a Tag column, or the number corresponding
                                        // to the relation if this is a relation column

        if ((op1ID >= 0) && (nextPop != null) && (nextPop.getValueType() == cvtOperand))
        {
          Query<?>.ItemOperatorHTC operatorCell = getOperatorCell(nextPop, itemOpEqualTo);

          if ((operatorCell == null) || (operatorCell.restrictedInput == false))
            operatorCell = getOperatorCell(nextPop, itemOpContain);

          if (operatorCell == null)
          {
            if ((tempDASD == false) && queryHasOperand(query, getQueryType(row), 2, cellVal, GenericNonRecordHTC.blankCell))
              htFields.edit(row, OPERAND_2_COL_NDX);
          }
          else
          {
            row.setCellValue(nextColNdx, operatorCell);

            if ((tempDASD == false) && queryHasOperand(query, getQueryType(row), 3, cellVal, operatorCell))
              htFields.edit(row, OPERAND_3_COL_NDX);
          }
        }
        else
        {
          if ((tempDASD == false) && queryHasOperand(query, getQueryType(row), 2, cellVal, GenericNonRecordHTC.blankCell))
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

      if (disableAutoShowDropdownList) return;

      if (queryHasOperand(query, getQueryType(row), 3, row.getCell(OPERAND_1_COL_NDX), cellVal))
        htFields.edit(row, OPERAND_3_COL_NDX);
    });

//---------------------------------------------------------------------------

    htFields.addColAltPopulatorWithActionHandler(hdtNone, ctEditableUnlimitedDropDown, new VariablePopulator(), onAction);

    htFields.getColumns().forEach(col -> col.setDontCreateNewRecord(true));

    htFields.addRefreshHandler(tabPane::requestLayout);

    htFields.addRemoveMenuItem(row -> row != htFields.getLastRow());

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

  // sources parameter is assumed empty and needs to be populated by this function so it can be used by the caller

  private static QuerySource getCombinedRecordSource(Map<HyperTableRow, QuerySource> sources)
  {
    // Build list of sources and list of unfiltered types

    boolean hasFiltered = false, hasUnfiltered = false;
    EnumSet<RecordType> unfilteredTypes = EnumSet.noneOf(RecordType.class);

    for (Entry<HyperTableRow, QuerySource> entry : sources.entrySet())
    {
      QuerySource source = entry.getValue();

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
      return new CombinedFilteredQuerySource(sources.values());

    return new CombinedUnfilteredQuerySource(EnumSet.noneOf(RecordType.class));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

 // If any of the queries are unfiltered, they will all be treated as unfiltered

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

    if (customLogic)
    {
      if (tfCustomLogic.getText().isBlank())
        return falseWithErrorPopup("No custom evaluation logic expression has been entered.", tfCustomLogic);

      try
      {
        BoolExpression.create(tfCustomLogic.getText());
      }
      catch (ParseException e)
      {
        return falseWithErrorPopup("Error while parsing custom logic expression: " + getThrowableMessage(e), tfCustomLogic);
      }
    }

    Map<HyperTableRow, Query<?>> queries = new LinkedHashMap<>();
    Map<HyperTableRow, QuerySource> sources = new LinkedHashMap<>();

    for (HyperTableRow row : htFields.dataRows())
    {
      if (row.getID(QUERY_COL_NDX) < 0) continue;

      QueryType type = getQueryType(row);
      Query<?> query = getQuery(row);

      if (query == null) continue;

      if (query.needsMentionsIndex() && (db.waitUntilRebuildIsDone() == false))
        return false;

      queries.put(row, query);
      sources.put(row, query.getSource(type, row));

      if (query.autoShowDescription())
        showDesc = true;
    }

    resultsTable.reset(this);
    recordToRow.clear();
    webView.getEngine().loadContent("");

    if (setCaption)
      setCaption();

    QuerySource combinedSource = getCombinedRecordSource(sources);

    searchLinkedRecords = combinedSource.recordType() != hdtNone;

    tvResults.setItems(FXCollections.emptyObservableList());

    // Evaluate record queries

    HyperTask task = new HyperTask("Query", "Running query...", combinedSource.size())
    {

//---------------------------------------------------------------------------

      @Override protected void call() throws CancelledTaskException, HyperDataException
      {
        resultsBackingList.clear();

        Map<HyperTableRow, Integer> rowNumbers = new HashMap<>(sources.size());
        Map<Integer, Boolean> results = new HashMap<>(sources.size());

        for (HyperTableRow row : sources.keySet())
        {
          rowNumbers.put(row, tvFields.getItems().indexOf(row) + 1);
          queries.get(row).init(row.getCell(OPERAND_1_COL_NDX), row.getCell(OPERAND_2_COL_NDX), row.getCell(OPERAND_3_COL_NDX));
        }

        Iterator<HDT_Record> recordIterator = combinedSource.iterator();

        try
        {
          BoolExpression expr = customLogic ? BoolExpression.create(tfCustomLogic.getText()) : null;

          while (recordIterator.hasNext())
          {
            incrementAndUpdateProgress(50);

            HDT_Record record = recordIterator.next();

            boolean firstRow = true, add = false;

            for (Entry<HyperTableRow, QuerySource> entry : sources.entrySet())
            {
              HyperTableRow row = entry.getKey();
              QuerySource source = entry.getValue();
              Query<?> query = queries.get(row);

              @SuppressWarnings("unchecked")
              boolean result = source.contains(record) && ((Query<HDT_Record>)query).evaluate(record, row, row.getCell(OPERAND_1_COL_NDX),
                                                                                                           row.getCell(OPERAND_2_COL_NDX),
                                                                                                           row.getCell(OPERAND_3_COL_NDX));
              if (customLogic)    results.put(rowNumbers.get(row), result);
              else if (firstRow)  add = result;
              else if (orLogic)   add = add || result;
              else                add = add && result;

              firstRow = false;
            }

            if (customLogic)
            {
              if (BoolEvaluator.evaluate(expr, results))
                addRecord(record, false);
            }
            else if (add)
              addRecord(record, false);
          }
        }
        catch (ParseException e)
        {
          throw new HyperDataException("Error while evaluating custom logic expression: " + getThrowableMessage(e), e);
        }
      }

//---------------------------------------------------------------------------

    };

    task.setShowDialogImmediately(true);
    task.addDoneHandler(state -> queries.values().forEach(query -> query.cleanup(state)));

    boolean succeeded = task.runWithProgressDialog() == State.SUCCEEDED;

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
   * Runs an automated test sequence covering a query favorite reopened in a new query tab. Invoked from
   * the Test Console with the transient test database loaded.
   * <p>
   * The favorite is saved from a tab with two "where field" rows for work records, each searching titles
   * for its own text, combined with Or. That tab is never run, so its query instances never receive any
   * search text. The favorite keeps only each cell's ID, text and record type (see
   * {@link #favoriteFromFields favoriteFromFields}), and each row of the tab the favorite reopens in must
   * run with an instance of its own: a row evaluating through the original tab's instance would search
   * with no text, and rows sharing one instance would both search for the last row's text.
   */
  public static void runTests()
  {
    if (db.isOffline())
    {
      errorPopup("No database is currently loaded.");
      return;
    }

    PopupRobot.setActive(true);
    PopupRobot.clear();

    HDT_Work alphaWork   = db.createNewBlankRecord(hdtWork),
             bravoWork   = db.createNewBlankRecord(hdtWork),
             charlieWork = db.createNewBlankRecord(hdtWork);

    alphaWork  .setName("Query favorite test alpha");
    bravoWork  .setName("Query favorite test bravo");
    charlieWork.setName("Query favorite test charlie");

    List<String> rowTexts = List.of("favorite test alpha", "favorite test bravo");

    // Cross-step state: the tab the favorite is saved from, the favorite, and the tab it reopens in

    QueryCtrlr[] savedFromTab = new QueryCtrlr[1], reopenedTab = new QueryCtrlr[1];
    QueryFavorite[] favorite = new QueryFavorite[1];

    FXTestSequencer seq = new FXTestSequencer();

    seq.setFinalizer(() -> runDelayedInFXThread(1, 200, () ->
    {
      for (QueryCtrlr ctrlr : Arrays.asList(reopenedTab[0], savedFromTab[0]))
      {
        if ((ctrlr == null) || (ctrlr.tabPane.getTabs().contains(ctrlr.getTab()) == false)) continue;

        ctrlr.tabPane.getSelectionModel().select(ctrlr.getTab());
        ctrlr.queriesTabCtrlr.closeCurrentView();
      }

      PopupRobot.setActive(false);
      PopupRobot.clear();

      db.deleteRecord(alphaWork);
      db.deleteRecord(bravoWork);
      db.deleteRecord(charlieWork);
    }));

    seq.setDelayMS(400)

      // Open a new query tab (showSearch with doSearch false opens and selects one without filling in its
      // rows), give it the two rows and Or logic, and save the favorite from it

      .thenRun(() ->
      {
        QueryCtrlr previous = ui.queryHyperTab().curQueryCtrlr();

        ui.showSearch(false, qtWorks, QUERY_WHERE_FIELD, null, null, null, "");

        QueryCtrlr ctrlr = ui.queryHyperTab().curQueryCtrlr();

        assertNotNull(ctrlr, "No query tab was opened.");
        assertNotSame(previous, ctrlr, "No new query tab was opened.");

        savedFromTab[0] = ctrlr;

        ctrlr.disableAutoShowDropdownList = true;
        ctrlr.htFields.clear();

        rowTexts.forEach(text ->
        {
          HyperTableRow row = ctrlr.htFields.newDataRow();

          ctrlr.htFields.selectID(QUERY_TYPE_COL_NDX, row, qtWorks.getCode());
          ctrlr.htFields.selectID(QUERY_COL_NDX     , row, QUERY_WHERE_FIELD);
          ctrlr.htFields.selectID(OPERAND_1_COL_NDX , row, tagTitle.num);
          ctrlr.htFields.selectID(OPERAND_2_COL_NDX , row, itemOpContain.favID);

          row.setCellValue(OPERAND_3_COL_NDX, new GenericNonRecordHTC(text, hdtNone));
        });

        ctrlr.disableAutoShowDropdownList = false;
        ctrlr.tgLogic.selectToggle(ctrlr.btnOr);

        assertTitleContainsRows(ctrlr, rowTexts, "original tab");

        favorite[0] = ctrlr.favoriteFromFields("Query favorite test", false);
      })

      // Reopen the favorite the way its Favorites menu item does; with auto-execute off, it is not run

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr previous = ui.queryHyperTab().curQueryCtrlr();

        favorite[0].fire();

        QueryCtrlr ctrlr = ui.queryHyperTab().curQueryCtrlr();

        assertNotNull(ctrlr, "Reopening the favorite did not open a query tab.");
        assertNotSame(previous, ctrlr, "Reopening the favorite did not open a new query tab.");

        reopenedTab[0] = ctrlr;
      })

      // The favorite holds no cell tied to a query instance, the reopened rows match the saved ones, and
      // each has a query instance of its own rather than the one in the same row of the tab the favorite
      // was saved from

      .thenRunAfterDelay(() ->
      {
        QueryCtrlr reopened = reopenedTab[0];

        assertTitleContainsRows(reopened, rowTexts, "reopened tab");

        List<HyperTableRow> savedFromRows = savedFromTab[0].htFields.dataRowStream().toList(),
                            rows          = reopened       .htFields.dataRowStream().toList();

        for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
        {
          for (HyperTableCell cell : favorite[0].rows.get(rowNdx).cells)
            assertFalse((cell instanceof QueryCell) || (cell instanceof Query<?>.ItemOperatorHTC), "Row " + (rowNdx + 1) + " of the favorite holds a cell tied to a query instance.");

          assertNotSame(getQuery(savedFromRows.get(rowNdx)), getQuery(rows.get(rowNdx)), "Row " + (rowNdx + 1) + " of the reopened tab uses the query instance of the tab the favorite was saved from.");
        }
      })

      // Run the reopened favorite: each row finds the work whose title contains its own text, and the
      // charlie work, which contains neither, is not found

      .thenRunAfterDelay(() ->
      {
        assertTrue(reopenedTab[0].btnExecuteClick(false), "The reopened favorite did not run.");

        Set<HDT_Record> found = new HashSet<>();

        reopenedTab[0].results().forEach(resultRow -> found.add(resultRow.getRecord()));

        assertEquals(Set.of(alphaWork, bravoWork), found, "The reopened favorite should find exactly the alpha and bravo works.");
      })

      .thenExpectLackOfPopupAfterDelay()

      .start();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asserts that the tab has one "where field" row for each text, set to Title, Contains text and that
   * text, that no two rows share a query instance, and that the rows are combined with Or.
   */
  private static void assertTitleContainsRows(QueryCtrlr ctrlr, List<String> texts, String tabDesc)
  {
    List<HyperTableRow> rows = ctrlr.htFields.dataRowStream().toList();
    Set<Query<?>> queries = Collections.newSetFromMap(new IdentityHashMap<>());

    assertEquals(texts.size(), rows.size(), "Wrong number of rows in the " + tabDesc + '.');

    for (int rowNdx = 0; rowNdx < rows.size(); rowNdx++)
    {
      HyperTableRow row = rows.get(rowNdx);
      String inRow = " in row " + (rowNdx + 1) + " of the " + tabDesc + '.';

      assertEquals(QUERY_WHERE_FIELD  , row.getID(QUERY_COL_NDX)                  , "The query is not \"where field\"" + inRow);
      assertEquals(tagTitle.num       , row.getID(OPERAND_1_COL_NDX)              , "The field is not Title" + inRow);
      assertEquals(itemOpContain.favID, row.getID(OPERAND_2_COL_NDX)              , "The operator is not \"Contains text\"" + inRow);
      assertEquals(texts.get(rowNdx)  , getCellText(row.getCell(OPERAND_3_COL_NDX)), "Wrong search text" + inRow);
      assertNotNull(getQuery(row), "No query instance" + inRow);

      queries.add(getQuery(row));
    }

    assertEquals(rows.size(), queries.size(), "Rows of the " + tabDesc + " share a query instance.");
    assertSame(ctrlr.btnOr, ctrlr.tgLogic.getSelectedToggle(), "The rows of the " + tabDesc + " are not combined with Or.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

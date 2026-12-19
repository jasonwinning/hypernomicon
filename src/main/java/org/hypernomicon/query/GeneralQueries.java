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

import static org.hypernomicon.model.HyperDB.db;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.QueryType.*;
import static org.hypernomicon.query.WorkQueries.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.view.cellValues.HyperTableCell.*;

import java.util.*;
import java.util.function.Function;
import java.util.function.Supplier;

import org.apache.commons.lang3.mutable.MutableBoolean;

import org.hypernomicon.model.Exceptions.HDB_InternalError;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.searchKeys.*;
import org.hypernomicon.model.unities.*;
import org.hypernomicon.query.Query.FilteredRecordQuery;
import org.hypernomicon.query.Query.RecordQuery;
import org.hypernomicon.query.sources.QuerySource;
import org.hypernomicon.view.cellValues.HyperTableCell;
import org.hypernomicon.view.mainText.MainTextUtil;
import org.hypernomicon.view.populators.*;
import org.hypernomicon.view.wrappers.HyperTableRow;

import javafx.concurrent.Worker.State;

//---------------------------------------------------------------------------

public final class GeneralQueries
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private GeneralQueries() { throw new UnsupportedOperationException("Instantiation is not allowed."); }

  // Numeric IDs associated with queries should never be changed. Changing them could break user query favorite settings.

  public static final int QUERY_WITH_NAME_CONTAINING      =  1,  // "with name containing"
                          QUERY_ANY_FIELD_CONTAINS        =  2,  // "where any field contains"
                          QUERY_LIST_ALL                  =  3,  // "list all records"
                          QUERY_WHERE_FIELD               =  4,  // "where field"
                          QUERY_WHERE_RELATIVE            =  5,  // "where set of records related by being"
                          QUERY_WHERE_KEY_WORKS           =  6,  // "where key works"
                          QUERY_RECORD_TYPE               =  7,  // "record type equals"
                          QUERY_RECORD_EQUALS             =  8,  // "show specified record"
                          QUERY_ASSOCIATED_WITH_PHRASE    =  9,  // "show the record this phrase would link to"
                          QUERY_LINKING_TO_RECORD         = 10,  // "with description linking to record"
                          QUERY_MATCHING_RECORD           = 11,  // "with any text that would link to this record"
                          QUERY_MATCHING_STRING           = 12,  // "with any text that would link to a record having this search key"
                          QUERY_MENTIONED_BY              = 13,  // "that are mentioned by record"
                          QUERY_WHERE_DISPLAYED_RECORDS   = 14,  // "where displayed records"
                          QUERY_WITH_ORPHANED_IMG_REFS    = 15,  // "with img tag pointing to non-existing Misc. File record"
                          QUERY_MATCHING_WORK_OR_SUBWORKS = 16;  // "with any text that would link to this work or its child works"

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void addQueries(List<Supplier<Query<?>>> queryFactories)
  {
    queryFactories.add(() -> new RecordQuery(QUERY_WITH_NAME_CONTAINING, "with name containing")
    {
      private String queryText;

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        clearOperands(row, vp1.getRestricted(row) ? 1 : 2);
        vp1.setRestricted(row, false);

        return false;
      }

      @Override public void init(QuerySource rowSource, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        queryText = convertToEnglishChars(getCellText(op1)).toLowerCase(Locale.ROOT);
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        String nameEngChar = switch (record.getType())
        {
          case hdtPerson -> ((HDT_Person)record).getFullName(true);
          case hdtWorkFile -> convertToEnglishChars(record.defaultCellText());

          default -> record.getNameEngChar();
        };

        return (queryText.isEmpty() == false) && nameEngChar.toLowerCase(Locale.ROOT).contains(queryText);
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum == 1; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_ANY_FIELD_CONTAINS, "where any field contains")
    {
      private String queryText;
      private boolean includeObjectNames;

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        clearOperands(row, vp1.getRestricted(row) ? 1 : 2);
        vp1.setRestricted(row, false);

        return false;
      }

      @Override public void init(QuerySource rowSource, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        queryText = convertToEnglishChars(getCellText(op1)).toLowerCase(Locale.ROOT);

        // A row for a single record type also searches the names of the records each record points to,
        // such as a work's authors; an "any records" row searches only each record's own text

        includeObjectNames = rowSource.recordType() != hdtNone;
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        if (queryText.isBlank())
          return false;

        List<String> list = new ArrayList<>();
        record.getAllStrings(list, includeObjectNames, true, true);

        return list.stream().anyMatch(str -> str.toLowerCase(Locale.ROOT).contains(queryText));
      }

      @Override public boolean autoShowDescription() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum == 1; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_LIST_ALL, "list all records")
    {
      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        clearOperands(row, 1);
        return true;
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return true;
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return false; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_RECORD_TYPE, "record type equals")
    {
      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        vp1.setPopulator(row, new RecordTypePopulator(allRealRecordTypesExceptHubs()));
        return true;
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return record.getType() == getCellType(op1);
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum == 1; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new QueryWhereField(QUERY_WHERE_FIELD, "where field"));

    queryFactories.add(() -> new QueryWhereBibField(QUERY_WHERE_BIB_FIELD, "where bibliographic field"));

    queryFactories.add(() -> new QueryWhereRelative(QUERY_WHERE_RELATIVE, "where set of records related by being"));

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new FilteredRecordQuery(QUERY_RECORD_EQUALS, "show specified record")
    {
      @Override public boolean isRecordOperand(int opNum) { return opNum == 2; }

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeInit(row, vp1, vp2);
      }

      @Override public boolean op1Change(HyperTableCell op1, HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeOpChange(op1, row, vp2);
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return true;
      }

      @Override protected void runFilter(LinkedHashSet<HDT_Record> records, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        HDT_Record specifiedRecord = getRecord(op2);
        if (HDT_Record.isEmpty(specifiedRecord, false) == false)
          records.add(specifiedRecord);
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum < 3; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new QueryWhereKeyWorks(QUERY_WHERE_KEY_WORKS, "where key works"));

    queryFactories.add(() -> new QueryWhereDisplayedRecords(QUERY_WHERE_DISPLAYED_RECORDS, "where displayed records"));

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new FilteredRecordQuery(QUERY_ASSOCIATED_WITH_PHRASE, "show the record(s) this phrase would link to")
    {
      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        vp1.setRestricted(row, false);
        return true;
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return true;
      }

      @Override protected void runFilter(LinkedHashSet<HDT_Record> records, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        List<KeywordLink> linkList = KeywordLinkScanner.scan(getCellText(op1));
        if (linkList.size() > 0)
          records.addAll(linkList.stream().flatMap(KeywordLink::recordStream).toList());
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum == 1; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_LINKING_TO_RECORD, "with description linking to record")
    {
      @Override public boolean isRecordOperand(int opNum) { return opNum == 2; }

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeInit(row, vp1, vp2);
      }

      @Override public boolean op1Change(HyperTableCell op1, HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeOpChange(op1, row, vp2);
      }

      private final MutableBoolean choseNotToWait = new MutableBoolean();

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) throws HyperDataException
      {
        HDT_Record specifiedRecord = getRecord(op2);
        if (HDT_Record.isEmpty(specifiedRecord, false)) return false;

        boolean result = db.firstMentionsSecond(record, specifiedRecord, true, choseNotToWait);

        if (choseNotToWait.isTrue()) // Mentions index rebuild should never be running here
          throw new HDB_InternalError(54681);

        return result;
      }

      @Override public boolean needsMentionsIndex() { return true; }

      @Override public boolean autoShowDescription() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum < 3; }

      @Override public boolean show(QueryType queryType, RecordType recordType)
      {
        return (queryType == qtAllRecords) || HDT_RecordWithDescription.class.isAssignableFrom(recordType.getRecordClass());
      }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new FilteredRecordQuery(QUERY_MATCHING_RECORD, "with any text that would link to this record")
    {
      @Override public boolean isRecordOperand(int opNum) { return opNum == 2; }

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeInit(row, vp1, vp2);
      }

      @Override public boolean op1Change(HyperTableCell op1, HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeOpChange(op1, row, vp2);
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return true;
      }

      private final MutableBoolean choseNotToWait = new MutableBoolean();

      @Override protected void runFilter(LinkedHashSet<HDT_Record> records, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) throws HyperDataException
      {
        HDT_Record specifiedRecord = getRecord(op2);
        if (HDT_Record.isEmpty(specifiedRecord, false)) return;

        Set<HDT_Record> mentioners = db.getMentionerSet(specifiedRecord, false, choseNotToWait);

        if (choseNotToWait.isTrue())
          throw new HDB_InternalError(61187); // Mentions index rebuild should never be running here

        records.addAll(mentioners);
        records.remove(specifiedRecord);

        if (specifiedRecord.getType() == hdtWork)
          ((HDT_Work) specifiedRecord).workFiles.forEach(records::remove);
      }

      @Override public boolean needsMentionsIndex() { return true; }

      @Override public boolean autoShowDescription() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum < 3; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

  //---------------------------------------------------------------------------
  //---------------------------------------------------------------------------

    queryFactories.add(() -> new FilteredRecordQuery(QUERY_MATCHING_WORK_OR_SUBWORKS, "with any text that would link to this work or its child works")
    {
      @Override public boolean isRecordOperand(int opNum) { return opNum == 1; }

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        RecordByTypePopulator rtp = new RecordByTypePopulator();

        vp1.setPopulator(row, rtp);

        rtp.setRecordType(row, hdtWork);
        rtp.populate(row, false);

        return true;
      }

    //---------------------------------------------------------------------------

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        return true;
      }

    //---------------------------------------------------------------------------

      private final MutableBoolean choseNotToWait = new MutableBoolean();

      @Override protected void runFilter(LinkedHashSet<HDT_Record> records, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) throws HyperDataException
      {
        HDT_Work specifiedRecord = getRecord(op1);

        choseNotToWait.setFalse();  // Cleared first, since the walk below stops when it is true
        addMentionersOfWorkAndSubworks(records, specifiedRecord);

        if (choseNotToWait.isTrue())
          throw new HDB_InternalError(61187); // Mentions index rebuild should never be running here
      }

    //---------------------------------------------------------------------------

      /** Stops at the first work whose mentioners could not be had without waiting, leaving runFilter to report it */
      private void addMentionersOfWorkAndSubworks(LinkedHashSet<HDT_Record> records, HDT_Work curWork)
      {
        if (HDT_Record.isEmpty(curWork, false) || choseNotToWait.isTrue()) return;

        Set<HDT_Record> mentioners = db.getMentionerSet(curWork, false, choseNotToWait);

        if (choseNotToWait.isTrue()) return;

        records.addAll(mentioners);

        records.remove(curWork);
        curWork.workFiles.forEach(records::remove);

        curWork.subWorks.forEach(subWork -> addMentionersOfWorkAndSubworks(records, subWork));
      }

    //---------------------------------------------------------------------------

      @Override public boolean needsMentionsIndex() { return true; }

      @Override public boolean autoShowDescription() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum < 2; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_MATCHING_STRING, "with any text that would link to a record having this search key")
    {
      private Function<String, Iterable<Keyword>> keywordLookup = null;

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        vp1.setRestricted(row, false);
        return true;
      }

      @Override public void init(QuerySource rowSource, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) throws HyperDataException
      {
        keywordLookup = SearchKeys.buildAdHocLookup(getCellText(op1));
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        if (keywordLookup == null) return false;

        List<String> list = new ArrayList<>();
        record.getAllStrings(list, true, true, false);

        return list.stream().anyMatch(str -> KeywordLinkScanner.scan(str, keywordLookup).size() > 0);
      }

      @Override public void cleanup(State state)
      {
        keywordLookup = null;
      }

      @Override public boolean autoShowDescription() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum == 1; }

      @Override public boolean show(QueryType queryType, RecordType recordType) { return true; }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_MENTIONED_BY, "that are mentioned by record")
    {
      @Override public boolean isRecordOperand(int opNum) { return opNum == 2; }

      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeInit(row, vp1, vp2);
      }

      @Override public boolean op1Change(HyperTableCell op1, HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        return recordByTypeOpChange(op1, row, vp2);
      }

      private final MutableBoolean choseNotToWait = new MutableBoolean();

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3) throws HyperDataException
      {
        HDT_Record specifiedRecord = getRecord(op2);
        if (HDT_Record.isEmpty(specifiedRecord, false)) return false;

        boolean result = db.firstMentionsSecond(specifiedRecord, record, true, choseNotToWait);

        if (choseNotToWait.isTrue()) // Mentions index rebuild should never be running here
          throw new HDB_InternalError(54681);

        return result;
      }

      @Override public boolean needsMentionsIndex() { return true; }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return opNum < 3; }

      @Override public boolean show(QueryType queryType, RecordType recordType)
      {
        return (queryType == qtAllRecords) || HDT_RecordWithDescription.class.isAssignableFrom(recordType.getRecordClass());
      }
    });

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

    queryFactories.add(() -> new RecordQuery(QUERY_WITH_ORPHANED_IMG_REFS, "with img tag pointing to non-existing Misc. File record")
    {
      @Override public boolean initRow(HyperTableRow row, VariablePopulator vp1, VariablePopulator vp2, VariablePopulator vp3)
      {
        clearOperands(row, 1);
        return true;
      }

      @Override public boolean evaluate(HDT_Record record, HyperTableRow row, HyperTableCell op1, HyperTableCell op2, HyperTableCell op3)
      {
        if (record instanceof HDT_RecordWithMainText recordWMT)
        {
          MainText mainText = recordWMT.getMainText();

          return MainTextUtil.findEmbeddedFileTags(mainText.getHtml()).stream().anyMatch(tag -> tag.miscFile() == null);
        }

        return false;
      }

      @Override public boolean hasOperand(int opNum, HyperTableCell op1, HyperTableCell op2) { return false; }
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

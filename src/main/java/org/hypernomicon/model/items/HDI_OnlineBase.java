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

package org.hypernomicon.model.items;

import java.util.List;

import org.hypernomicon.model.Exceptions.HDB_InternalError;
import org.hypernomicon.model.Exceptions.RelationCycleException;
import org.hypernomicon.model.HDI_Schema;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.HDT_Record;

//---------------------------------------------------------------------------

public abstract class HDI_OnlineBase<HDI_Derived extends HDI_OfflineBase> extends HDI_Base
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected final HDT_Record record;

//---------------------------------------------------------------------------

  public HDI_OnlineBase(HDI_Schema schema, HDT_Record record)
  {
    super(schema);
    this.record = record;
  }

//---------------------------------------------------------------------------

  public void expire() { }

  public abstract void setFromOfflineValue(HDI_Derived val, Tag tag) throws RelationCycleException, HDB_InternalError;

  public abstract void getToOfflineValue(HDI_Derived val, Tag tag);

  /**
   * @throws HDB_InternalError if a non-expired record has a positive ID
   */
  public void resolvePointers() throws HDB_InternalError { }

  /**
   * Add strings associated with this item and tag to the passed-in list for search and indexing purposes.
   * @param list The passed-in list where strings are being accumulated
   * @param tag The tag which further specifies which strings to add
   * @param includeObjectNames Whether to include the names of the records the item points to (the objects
   * of its record's relations), never those of the records that point to its record
   * <p>For example, if this is called on a debate record, the larger debate names would be added as well. An
   * author with no person record is part of the record's own text, so it is added either way.</p>
   * <p>The "where any field contains" query passes true if and only if the search is constrained
   * to a certain record type.</p>
   * @param engChar If true, add text converted to English characters
   */
  public abstract void getStrings(List<String> list, Tag tag, boolean includeObjectNames, boolean engChar);

  public abstract String getResultTextForTag(Tag tag, boolean limitTo20Items);

  public abstract int getResultCount(Tag tag);

  /**
   * Whether the item's value for the tag includes the record, as {@link #getResultTextForTag} shows the
   * value and {@link #getResultCount} counts it. The items of the fields whose value is records answer
   * it: pointers to records, a path's folder and authors (only the authors who are person records can be
   * included). Every other item answers false, including items whose records are shown as text, such as
   * a description's display items.
   * @param tag The tag naming the field
   * @param target The record to look for; never null
   * @return True if the value includes the record
   */
  public boolean resultIncludes(Tag tag, HDT_Record target) { return false; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

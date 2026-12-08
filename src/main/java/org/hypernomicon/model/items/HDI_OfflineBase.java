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

import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.Util.*;

import java.util.Map;

import org.hypernomicon.model.*;
import org.hypernomicon.model.records.RecordState;
import org.hypernomicon.model.records.RecordType;

//---------------------------------------------------------------------------

public abstract class HDI_OfflineBase extends HDI_Base
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final char QUOTE = '"';
  public static final String HDX_INDENT = "  ";

  protected final RecordState recordState;

//---------------------------------------------------------------------------

  public HDI_OfflineBase(HDI_Schema schema, RecordState recordState)
  {
    super(schema);
    this.recordState = recordState;
  }

//---------------------------------------------------------------------------

  public abstract void setFromXml(HDX_Element element, String nodeText, Map<Tag, HDI_OfflineBase> nestedItems);

  public abstract void writeToXml(Tag tag, StringBuilder xml);

//---------------------------------------------------------------------------

  public RecordState getRecordState() { return recordState; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void writePointerTagWithNestedPointers(StringBuilder xml, Tag tag, int objID, String value, Map<Tag, HDI_OfflineBase> map)
  {
    writePointerTagWithNestedPointers(xml, tag, objID, -1, "", value, map, false);
  }

  static void writePointerTagWithNestedPointers(StringBuilder xml, Tag tag, int objID, int ord, String value, Map<Tag, HDI_OfflineBase> map)
  {
    writePointerTagWithNestedPointers(xml, tag, objID, ord, "", value, map, false);
  }

  /**
   * @param attribs Further attributes for the tag, each preceded by a space (see {@link #optionalAttribute}), or ""
   */
  protected static void writePointerTagWithNestedPointers(StringBuilder xml, Tag tag, int objID, String attribs, String value, Map<Tag, HDI_OfflineBase> map, boolean noIDOk)
  {
    writePointerTagWithNestedPointers(xml, tag, objID, -1, attribs, value, map, noIDOk);
  }

  private static void writePointerTagWithNestedPointers(StringBuilder xml, Tag tag, int objID, int ord, String attribs, String value, Map<Tag, HDI_OfflineBase> map, boolean noIDOk)
  {
    if ((objID < 1) && (noIDOk == false)) return;

    if (map.isEmpty())
    {
      writePointerTag(xml, tag, objID, hdtNone, ord, attribs, value, noIDOk);
      return;
    }

    String idStr = "", ordStr = "";

    if (objID > 0) idStr  = " id="  + QUOTE + objID + QUOTE;
    if (ord > -1)  ordStr = " ord=" + QUOTE + ord   + QUOTE;

    xml.append(HDX_INDENT).append('<').append(tag.name).append(idStr).append(ordStr).append(attribs).append('>')
       .append(xmlContentEscaper.escape(value))
       .append(System.lineSeparator());

    map.forEach((nestedTag, nestedItem) ->
    {
      xml.append(HDX_INDENT);
      nestedItem.writeToXml(nestedTag, xml);
    });

    xml.append(HDX_INDENT).append("</").append(tag.name).append('>')
       .append(System.lineSeparator());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected static void writePointerTag(StringBuilder xml, Tag tag, int objID, RecordType objType, String value)
  {
    writePointerTag(xml, tag, objID, objType, -1, "", value, false);
  }

  protected static void writePointerTag(StringBuilder xml, Tag tag, int objID, RecordType objType, int ord, String value)
  {
    writePointerTag(xml, tag, objID, objType, ord, "", value, false);
  }

  /**
   * @param attribs Further attributes for the tag, each preceded by a space (see {@link #optionalAttribute}), or ""
   */
  protected static void writePointerTag(StringBuilder xml, Tag tag, int objID, RecordType objType, String attribs, String value, boolean noIDOk)
  {
    writePointerTag(xml, tag, objID, objType, -1, attribs, value, noIDOk);
  }

  private static void writePointerTag(StringBuilder xml, Tag tag, int objID, RecordType objType, int ord, String attribs, String value, boolean noIDOk)
  {
    if ((objID < 1) && (noIDOk == false)) return;

    String idStr = "", typeStr = "", ordStr = "";

    if (objID > 0)          idStr   = " id="   + QUOTE + objID                      + QUOTE;
    if (objType != hdtNone) typeStr = " type=" + QUOTE + Tag.getTypeTagStr(objType) + QUOTE;
    if (ord > -1)           ordStr  = " ord="  + QUOTE + ord                        + QUOTE;

    xml.append(HDX_INDENT).append('<').append(tag.name).append(typeStr).append(idStr).append(ordStr).append(attribs).append('>')
       .append(xmlContentEscaper.escape(value))
       .append("</").append(tag.name).append('>')
       .append(System.lineSeparator());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * An attribute for a tag, preceded by a space, or "" if the value is empty
   */
  protected static String optionalAttribute(String name, String value)
  {
    return value.isEmpty() ? "" : (' ' + name + '=' + QUOTE + xmlAttributeEscaper.escape(value) + QUOTE);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected static void writeStringTag(StringBuilder xml, Tag tag, String tagText)
  {
    if (tagText.isEmpty()) return;

    xml.append(HDX_INDENT).append('<').append(tag.name).append('>')
       .append(xmlContentEscaper.escape(tagText))
       .append("</").append(tag.name).append('>')
       .append(System.lineSeparator());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void writeBooleanTag(StringBuilder xml, Tag tag, boolean tf)
  {
    xml.append(HDX_INDENT).append('<').append(tag.name).append('>')
       .append(tf ? "true" : "false")
       .append("</").append(tag.name).append('>')
       .append(System.lineSeparator());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void writeBibiographicDateTag(StringBuilder xml, Tag tag, BibliographicDate bibDate)
  {
    if (BibliographicDate.isEmpty(bibDate)) return;

    xml.append(HDX_INDENT).append('<').append(tag.name).append(' ')
       .append(bibDate.toXmlAttribs())
       .append(" />")
       .append(System.lineSeparator());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

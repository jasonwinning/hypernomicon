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

package org.hypernomicon.model.authors;

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;

import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.Util.*;

import java.util.*;

import org.apache.commons.lang3.compare.ComparableUtils;

import org.hypernomicon.model.*;
import org.hypernomicon.model.items.HDI_OfflineBase;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.RecordState;
import org.hypernomicon.util.VersionNumber;

//---------------------------------------------------------------------------

public class HDI_OfflineAuthors extends HDI_OfflineBase
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static class OfflineAuthor
  {
    public int personID = -1;
    public PersonName name = PersonName.EMPTY;
    public Map<Tag, HDI_OfflineBase> nestedItems = null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  final List<OfflineAuthor> authors = new ArrayList<>();

//---------------------------------------------------------------------------

  public HDI_OfflineAuthors(HDI_Schema schema, RecordState recordState)
  {
    super(schema, recordState);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void setFromXml(HDX_Element element, String nodeText, Map<Tag, HDI_OfflineBase> nestedItems)
  {
    assert(element instanceof HDX_AuthorElement);

    HDX_AuthorElement authorElement = (HDX_AuthorElement) element;

    OfflineAuthor author = new OfflineAuthor();

    if (authorElement.getObjID() > 0)
      author.personID = authorElement.getObjID();
    else
    {
      author.name = nameFromXml(authorElement, nodeText);
      if (author.name.isEmpty()) return;
    }

    if (collEmpty(nestedItems) == false)
      author.nestedItems = nestedItems;

    authors.add(author);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * An author who is a person record is saved as the record's ID, with the person's name as the text,
   * for the reader. An author who is only a name is saved as the name's parts, in the attributes
   * {@code last_name} and {@code first_name} (see {@link HDX_AuthorElement}), with the name as the
   * author tables show it as the text, likewise for the reader.
   */
  @Override public void writeToXml(Tag tag, StringBuilder xml)
  {
    authors.forEach(author ->
    {
      String attribs, name;

      if (author.personID > 0)
      {
        attribs = "";
        name = db.persons.getByID(author.personID).getName().getLastFirst();
      }
      else
      {
        attribs = optionalAttribute(tagLastName.name, author.name.getLast()) + optionalAttribute(tagFirstName.name, author.name.getFirst());
        name = author.name.getLastFirst();
      }

      if (author.nestedItems != null)
        writePointerTagWithNestedPointers(xml, tag, author.personID, attribs, name, author.nestedItems, true);
      else
        writePointerTag(xml, tag, author.personID, hdtNone, attribs, name, true);
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The name of an author who is only a name, from its element: the parts in the element's name
   * attributes, or, in records XML without them (versions before 1.12), the element's text, which is
   * "Last, First" or a last name alone. That text is divided at its first comma and otherwise left as
   * it is; unlike the parser for typed names ({@link PersonName#PersonName(String)}), this does not
   * guess where a name without a comma divides, or change its case. A last name in that text that
   * contains a comma cannot be told apart from a last name followed by a first name, so it comes back
   * divided at that comma.
   */
  private static PersonName nameFromXml(HDX_AuthorElement element, String nodeText)
  {
    if (element.getPersonName() != null)
      return element.getPersonName();

    if (ComparableUtils.is(element.getDataVersion()).greaterThan(new VersionNumber(1, 11)))
      return PersonName.EMPTY;

    // The rest of this function is for backwards compatibility with records XML version 1.11

    String text = convertToSingleLine(nodeText).strip();
    int ndx = text.indexOf(',');

    return ndx < 0 ?
      new PersonName("", text)
    :
      new PersonName(text.substring(ndx + 1), text.substring(0, ndx));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

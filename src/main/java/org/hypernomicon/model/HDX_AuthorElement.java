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

package org.hypernomicon.model;

import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.util.StringUtil.*;

import java.util.*;

import javax.xml.stream.events.Attribute;

import org.hypernomicon.model.Exceptions.InvalidAttributeException;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.RecordState;
import org.hypernomicon.util.VersionNumber;

//---------------------------------------------------------------------------

/**
 * An author element. For an author who is a person record it carries the record's ID; for an author
 * who is only a name, the name's parts are in the attributes {@code last_name} and
 * {@code first_name}, each left out when empty, and the element's text is the name as the author
 * tables show it, for the reader. Records XML versions before 1.12 have no name attributes: the name
 * is the element's text.
 */
public class HDX_AuthorElement extends HDX_Element
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final PersonName personName;
  private final VersionNumber dataVersion;

//---------------------------------------------------------------------------

  private HDX_AuthorElement(Iterator<Attribute> otherAttributesIt, RecordState xmlRecord, PersonName personName, VersionNumber dataVersion) throws InvalidAttributeException
  {
    super(tagAuthor, otherAttributesIt, xmlRecord);

    this.personName = personName;
    this.dataVersion = dataVersion;
  }

//---------------------------------------------------------------------------

  /**
   * The name given by the element's name attributes, or null if it has neither
   */
  public PersonName getPersonName() { return personName; }

  public VersionNumber getDataVersion() { return dataVersion; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static HDX_AuthorElement create(Iterator<Attribute> attributesIt, RecordState xmlRecord, VersionNumber dataVersion) throws InvalidAttributeException
  {
    List<Attribute> otherAttributes = new ArrayList<>();
    String first = null, last = null;

    while (attributesIt.hasNext())
    {
      Attribute attribute = attributesIt.next();
      String attributeName = attribute.getName().toString();

      if      (tagFirstName.name.equals(attributeName)) first = attribute.getValue();
      else if (tagLastName .name.equals(attributeName)) last  = attribute.getValue();
      else                                              otherAttributes.add(attribute);
    }

    PersonName personName = (first == null) && (last == null) ? null : new PersonName(safeStr(first), safeStr(last));

    return new HDX_AuthorElement(otherAttributes.iterator(), xmlRecord, personName, dataVersion);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

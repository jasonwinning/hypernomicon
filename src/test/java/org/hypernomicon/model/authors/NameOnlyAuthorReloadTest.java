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

import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.ArrayList;
import java.util.List;

import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Work;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * An author who is only a name is saved in its XML element and must be read back with the same first
 * and last names it had.
 */
class NameOnlyAuthorReloadTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static TestHyperDB db;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    db.closeAndOpen();  // Leave no records behind for other test classes
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Each name comes back with the parts it had, as written, where the parser for typed names would
   * divide or recase its text differently: an organization kept whole as a last name, names in one
   * case, a first name alone, a first name containing a comma, and last names containing a comma. The
   * authors keep their order, and an editor (whose role is saved in a nested element) keeps the role.
   */
  @Test
  void namesComeBackAsTheyWere()
  {
    List<PersonName> names = List.of
    (
      new PersonName(""           , "Alpha Bravo Institute"),
      new PersonName(""           , "ALPHA"                ),
      new PersonName("bravo"      , "alpha"                ),
      new PersonName("Alpha Bravo", ""                     ),
      new PersonName("Alpha, Jr." , "Bravo"                ),
      new PersonName("Alpha"      , "Bravo, Jr."           ),
      new PersonName(""           , "Alpha Bravo, Inc."    ),
      new PersonName("Alpha"      , "Bravo"                )
    );

    HDT_Work work = db.createNewBlankRecord(hdtWork);

    for (int ndx = 0; ndx < names.size(); ndx++)
      work.getAuthors().add(new RecordAuthor(work, names.get(ndx), ndx == 0 ? Roles.EDITOR : Roles.AUTHOR, Ternary.Unset));

    int workID = work.getID();

    db.saveAndReopen((_, xml) -> xml);

    List<RecordAuthor> authors = db.works.getByID(workID).getAuthors().stream().toList();

    assertEquals(names.size(), authors.size());

    for (int ndx = 0; ndx < names.size(); ndx++)
    {
      PersonName expected = names.get(ndx), actual = authors.get(ndx).getName();

      assertNull(authors.get(ndx).getPerson());
      assertEquals(expected.getFirst(), actual.getFirst(), "First name of \"" + expected.getLastFirst() + '"');
      assertEquals(expected.getLast (), actual.getLast (), "Last name of \""  + expected.getLastFirst() + '"');
    }

    assertEquals(Roles.EDITOR, authors.getFirst().getRoles());
    assertEquals(Roles.AUTHOR, authors.getLast ().getRoles());
  }

//---------------------------------------------------------------------------

  /**
   * The name's parts are saved in the attributes last_name and first_name, each left out when empty,
   * and the element's text is the name as the author tables show it.
   */
  @Test
  void nameIsSavedAsItsParts()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);

    for (PersonName name : List.of(new PersonName("Alpha", "Bravo, Jr."), new PersonName("", "Charlie Delta Institute"), new PersonName("Echo", "")))
      work.getAuthors().add(new RecordAuthor(work, name, Roles.AUTHOR, Ternary.Unset));

    List<String> xmlWithAuthors = new ArrayList<>();

    db.saveAndReopen((_, xml) ->
    {
      if (xml.contains("Charlie Delta Institute"))
        xmlWithAuthors.add(xml);

      return xml;
    });

    assertEquals(1, xmlWithAuthors.size());

    String xml = xmlWithAuthors.getFirst();

    assertTrue(xml.contains("<author last_name=\"Bravo, Jr.\" first_name=\"Alpha\">Bravo, Jr., Alpha</author>"));
    assertTrue(xml.contains("<author last_name=\"Charlie Delta Institute\">Charlie Delta Institute</author>"));
    assertTrue(xml.contains("<author first_name=\"Echo\">Echo</author>"));
  }

//---------------------------------------------------------------------------

  /**
   * In records XML before version 1.12, an author who is only a name has no name attributes, and the
   * name is the element's text: "Last, First" or a last name alone. It is divided at its first comma
   * and otherwise kept as it is, where the parser for typed names would divide or recase it.
   */
  @Test
  void textWithoutNameAttributesIsDividedAtItsFirstComma()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.getAuthors().add(new RecordAuthor(work, new PersonName("", "Placeholder"), Roles.AUTHOR, Ternary.Unset));

    int workID = work.getID();

    String savedElement = "<author last_name=\"Placeholder\">Placeholder</author>",
           olderElements = "<author>Alpha Bravo Institute</author><author>ALPHA</author><author>bravo, alpha</author>";

    db.saveAndReopen((_, xml) ->
    {
      if (xml.contains(savedElement) == false) return xml;

      return xml.replace(savedElement, olderElements).replace("<records version=\"1.12\"", "<records version=\"1.11\"");
    });

    List<RecordAuthor> authors = db.works.getByID(workID).getAuthors().stream().toList();

    assertEquals(3, authors.size());

    List<PersonName> expectedNames = List.of(new PersonName("", "Alpha Bravo Institute"), new PersonName("", "ALPHA"), new PersonName("alpha", "bravo"));

    for (int ndx = 0; ndx < expectedNames.size(); ndx++)
      assertTrue(expectedNames.get(ndx).sameAsWritten(authors.get(ndx).getName()), "Expected \"" + expectedNames.get(ndx).getLastFirst() + "\", got \"" + authors.get(ndx).getName().getLastFirst() + '"');
  }

//---------------------------------------------------------------------------

  /**
   * From records XML 1.12 on, the name is read only from the name attributes, and the element's text,
   * written for the reader, is not read: an element whose text differs from its attributes gets the
   * attributes' name, and an element with neither attribute is an empty name, so the author is dropped.
   */
  @Test
  void textIsNotReadFromVersion112On()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.getAuthors().add(new RecordAuthor(work, new PersonName("", "Text Test Placeholder"), Roles.AUTHOR, Ternary.Unset));

    int workID = work.getID();

    String savedElement = "<author last_name=\"Text Test Placeholder\">Text Test Placeholder</author>",
           editedElements = "<author last_name=\"Alpha\">Bravo, Charlie</author><author>Delta, Echo</author>";

    db.saveAndReopen((_, xml) -> xml.replace(savedElement, editedElements));

    List<RecordAuthor> authors = db.works.getByID(workID).getAuthors().stream().toList();

    assertEquals(1, authors.size(), "The element with no name attributes should have been dropped");
    assertTrue(new PersonName("", "Alpha").sameAsWritten(authors.getFirst().getName()), "Expected \"Alpha\", got \"" + authors.getFirst().getName().getLastFirst() + '"');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

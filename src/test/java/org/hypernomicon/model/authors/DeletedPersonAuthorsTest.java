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

import java.util.List;

import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.items.Ternary;
import org.hypernomicon.model.records.HDT_Person;
import org.hypernomicon.model.records.HDT_Work;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * Deleting a person record keeps the person in each work they are an author of, as an author without
 * a person record: the person's name, roles and in-file-name value, in the person's place among the
 * work's authors.
 */
class DeletedPersonAuthorsTest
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

  private static HDT_Person newPerson(PersonName name)
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    person.setName(name);
    return person;
  }

//---------------------------------------------------------------------------

  private static void assertNameOnlyAuthor(RecordAuthor author, PersonName name, Roles roles, Ternary inFileName)
  {
    String label = '"' + name.getLastFirst() + '"';

    assertNull(author.getPerson(), label + " should have no person record");
    assertTrue(name.sameAsWritten(author.getName()), "Expected " + label + ", got \"" + author.getName().getLastFirst() + '"');
    assertEquals(roles, author.getRoles(), "Roles of " + label);
    assertEquals(inFileName, author.getInFileName(), "In-file-name value of " + label);
  }

//---------------------------------------------------------------------------

  /**
   * In a work whose authors are all person records, the deleted person's name takes the person's place,
   * with the person's roles and in-file-name value, and the other person stays a person record.
   */
  @Test
  void workWithOnlyPersonRecordsKeepsTheName()
  {
    PersonName alphaName = new PersonName("Alpha", "Bravo");

    HDT_Person alpha   = newPerson(alphaName),
               charlie = newPerson(new PersonName("Charlie", "Delta"));

    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.getAuthors().add(alpha);
    work.getAuthors().add(charlie);
    work.setPersonRoles(alpha, Roles.EDITOR);
    work.setPersonIsInFileName(alpha, Ternary.True);

    db.deleteRecord(alpha);

    List<RecordAuthor> authors = work.getAuthors().stream().toList();

    assertEquals(2, authors.size());
    assertNameOnlyAuthor(authors.getFirst(), alphaName, Roles.EDITOR, Ternary.True);
    assertSame(charlie, authors.getLast().getPerson());
  }

//---------------------------------------------------------------------------

  /**
   * In a work that already has an author without a person record, the deleted person's name takes the
   * person's place, and no author is left holding the deleted record.
   */
  @Test
  void workWithAnAuthorWithoutARecordKeepsTheName()
  {
    PersonName echoName = new PersonName("Echo", "Foxtrot"),
               golfName = new PersonName("Golf", "Hotel");

    HDT_Person golf  = newPerson(golfName),
               india = newPerson(new PersonName("India", "Juliett"));

    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.getAuthors().add(new RecordAuthor(work, echoName, Roles.AUTHOR, Ternary.Unset));
    work.getAuthors().add(golf);
    work.getAuthors().add(india);
    work.setPersonRoles(golf, Roles.TRANSLATOR);
    work.setPersonIsInFileName(golf, Ternary.False);

    db.deleteRecord(golf);

    List<RecordAuthor> authors = work.getAuthors().stream().toList();

    assertEquals(3, authors.size());
    assertNameOnlyAuthor(authors.get(0), echoName, Roles.AUTHOR, Ternary.Unset);
    assertNameOnlyAuthor(authors.get(1), golfName, Roles.TRANSLATOR, Ternary.False);
    assertSame(india, authors.get(2).getPerson());
  }

//---------------------------------------------------------------------------

  /**
   * Every work of the deleted person keeps the name, including a work the person was the only author
   * of, and the names and roles are saved and read back as authors without person records.
   */
  @Test
  void everyWorkKeepsTheNameThroughAReload()
  {
    PersonName kiloName = new PersonName("Kilo", "Lima");

    HDT_Person kilo = newPerson(kiloName),
               mike = newPerson(new PersonName("Mike", "November"));

    HDT_Work sharedWork = db.createNewBlankRecord(hdtWork),
             soleWork   = db.createNewBlankRecord(hdtWork);

    sharedWork.getAuthors().add(mike);
    sharedWork.getAuthors().add(kilo);
    sharedWork.setPersonRoles(kilo, Roles.EDITOR);

    soleWork.getAuthors().add(kilo);

    int sharedWorkID = sharedWork.getID(), soleWorkID = soleWork.getID(), mikeID = mike.getID();

    db.deleteRecord(kilo);

    db.saveAndReopen((_, xml) -> xml);

    List<RecordAuthor> sharedAuthors = db.works.getByID(sharedWorkID).getAuthors().stream().toList(),
                       soleAuthors   = db.works.getByID(soleWorkID  ).getAuthors().stream().toList();

    assertEquals(2, sharedAuthors.size());
    assertSame(db.persons.getByID(mikeID), sharedAuthors.getFirst().getPerson());
    assertNameOnlyAuthor(sharedAuthors.getLast(), kiloName, Roles.EDITOR, Ternary.Unset);

    assertEquals(1, soleAuthors.size());
    assertNameOnlyAuthor(soleAuthors.getFirst(), kiloName, Roles.AUTHOR, Ternary.Unset);
  }

//---------------------------------------------------------------------------

  /**
   * Deleting a work's person authors one after the other keeps each one's name in its own place.
   */
  @Test
  void coAuthorsDeletedInTurnKeepTheirPlaces()
  {
    PersonName oscarName = new PersonName("Oscar", "Papa"),
               quebecName = new PersonName("Quebec", "Romeo");

    HDT_Person oscar  = newPerson(oscarName),
               quebec = newPerson(quebecName);

    HDT_Work work = db.createNewBlankRecord(hdtWork);

    work.getAuthors().add(oscar);
    work.getAuthors().add(quebec);

    db.deleteRecord(quebec);
    db.deleteRecord(oscar);

    List<RecordAuthor> authors = work.getAuthors().stream().toList();

    assertEquals(2, authors.size());
    assertNameOnlyAuthor(authors.getFirst(), oscarName , Roles.AUTHOR, Ternary.Unset);
    assertNameOnlyAuthor(authors.getLast (), quebecName, Roles.AUTHOR, Ternary.Unset);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

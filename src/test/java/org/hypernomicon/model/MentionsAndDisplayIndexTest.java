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

import org.hypernomicon.model.authors.RecordAuthors;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.unities.*;
import org.hypernomicon.model.unities.MainText.DisplayItem;
import org.hypernomicon.model.unities.MainText.DisplayItemType;

import org.junit.jupiter.api.*;

import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.view.mainText.MainTextUtil.*;

import static org.junit.jupiter.api.Assertions.*;

import java.time.Instant;
import java.util.List;
import java.util.Set;

import org.apache.commons.lang3.mutable.MutableBoolean;

//---------------------------------------------------------------------------

class MentionsAndDisplayIndexTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static TestHyperDB db;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    // This code will run once before all tests

    db = TestHyperDB.instance();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final MutableBoolean choseNotToWait = new MutableBoolean();

  private static boolean firstMentionsSecond(HDT_Record mentioner, HDT_Record target, boolean descOnly)
  {
    boolean rv = db.firstMentionsSecond(mentioner, target, descOnly, choseNotToWait);
    assertFalse(choseNotToWait.booleanValue());

    return rv;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the displayer's own display items name the displayed record. Asserts that the index
   * agrees, which holds whenever the displayed record is not united: the members of a unity report
   * each other's displayers.
   */
  private static boolean firstDisplaysSecond(HDT_RecordWithMainText displayer, HDT_RecordWithMainText displayed)
  {
    boolean rv1 = displayer.displayItemsStream().filter(item -> item.type == DisplayItemType.diRecord)
                                                .anyMatch(item -> item.record == displayed),
            rv2 = indexSaysDisplays(displayer, displayed);

    assertEquals(rv1, rv2);

    return rv1;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the index lists the displayer, as its main spoke, among the records displaying the displayed record.
   */
  private static boolean indexSaysDisplays(HDT_RecordWithMainText displayer, HDT_RecordWithMainText displayed)
  {
    HDT_RecordWithMainText mainSpoke = displayer.mainSpoke();

    return db.displayerStream(displayed).anyMatch(mainSpoke::equals);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean hasNoDisplayers(HDT_RecordWithMainText displayed)
  {
    return db.displayerStream(displayed).findAny().isEmpty();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Gives the term a further concept in the General glossary, under a sense of its own. */
  private static HDT_Concept addConceptWithSense(HDT_Term term)
  {
    HDT_Concept concept = db.createNewBlankRecord(hdtConcept);
    term.concepts.add(concept);
    concept.glossary.set(db.glossaries.getByID(1));
    concept.sense.set(db.createNewBlankRecord(hdtConceptSense));
    return concept;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Test
  void testFirstMentionsSecond()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Term[] termHolder = { null };

    try
    {
      assertDoesNotThrow(() -> person.setSearchKey("abcde", true));
      person.setName(new PersonName("abcde"));

      assertSame(person, HDT_Person.lookUpByName(new PersonName("abcde")), "lookUpByName should match the person record");

      assertFalse(firstMentionsSecond(person, person, false), "A record should not automatically be considered as \"mentioning\" itself.");
      assertFalse(firstMentionsSecond(person, person, true ), "A record should not automatically be considered as \"mentioning\" itself.");

      assertDoesNotThrow(() -> person.setSearchKey("", true));

      HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
      termHolder[0] = term;

      assertDoesNotThrow(() -> term.setSearchKey("abcde", true));

      assertTrue(firstMentionsSecond(person, term, false), "Person should mention the term because of the person name");
      person.setName(new PersonName("", ""));
      assertFalse(firstMentionsSecond(person, term, false), "Clearing the person name should update the mentions index");

      person.getMainText().setHtml("abcdefg");

      HDT_Concept concept = term.concepts.getFirst();

      assertTrue(firstMentionsSecond(person, term, false));

      assertFalse(firstMentionsSecond(term, concept, false), "A term should not be considered as \"mentioning\" its concepts or vice versa");
      assertFalse(firstMentionsSecond(term, concept, true ), "A term should not be considered as \"mentioning\" its concepts or vice versa");
      assertFalse(firstMentionsSecond(concept, term, false), "A term should not be considered as \"mentioning\" its concepts or vice versa");
      assertFalse(firstMentionsSecond(concept, term, true ), "A term should not be considered as \"mentioning\" its concepts or vice versa");

      assertTrue(db.getMentionerSet(term, false).contains(person));

      person.getMainText().setHtml("abcd");
      assertFalse(firstMentionsSecond(person, term, false));

      assertFalse(db.getMentionerSet(term, false).contains(person));

      person.getMainText().setHtml("abcde");
      assertTrue(firstMentionsSecond(person, term, false));

      assertTrue(db.getMentionerSet(term, false).contains(person));

      assertDoesNotThrow(() -> term.setSearchKey("abcdef", true));
      assertFalse(firstMentionsSecond(person, term, false));

      assertFalse(db.getMentionerSet(term, false).contains(person));
    }
    finally
    {
      HDT_Term term = termHolder[0];
      if (term != null)
        assertDoesNotThrow(() -> term.setSearchKey("", true));

      assertDoesNotThrow(() -> person.setSearchKey("", true));
      person.getMainText().setHtml("");
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testDisplayedAtAndTermMentionLogic()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();

    try
    {
      assertNotNull(concept);
      assertFalse(firstDisplaysSecond(concept, person));

      person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(concept)));

      assertTrue(firstDisplaysSecond(person, concept));

      Set<HDT_Record> set = db.getMentionerSet(concept, false);
      assertTrue(set.contains(person));

      set = db.getMentionerSet(term, false);
      assertTrue(set.contains(person), "A term's mentioners should include mentioners of its concepts.");

      person.getMainText().setDisplayItemsFromList(List.of());

      assertFalse(firstDisplaysSecond(person, concept));
      set = db.getMentionerSet(concept, false);
      assertFalse(set.contains(person));

      person.getMainText().setHtml("abcdefg");

      assertDoesNotThrow(() -> term.setSearchKey("abcde", true));

      assertTrue(firstMentionsSecond(person, term, false));

      assertTrue(firstMentionsSecond(person, concept, false), "A link through the term's key counts as a link to each of its concepts");
    }
    finally
    {
      assertDoesNotThrow(() -> term.setSearchKey("", true));
      person.getMainText().setHtml("");
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testEmbeddedMiscFiles()
  {
    HDT_MiscFile miscFile = db.createNewBlankRecord(hdtMiscFile);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    String imageTag = '<' + EMBEDDED_FILE_TAG + " id=\"" + miscFile.getID() + "\" width=\"300px\"/>";

    assertFalse(firstMentionsSecond(note, miscFile, false));
    assertFalse(firstMentionsSecond(note, miscFile, true ));

    note.getMainText().setHtml("<html><body><div> " + htmlEscaper.escape(imageTag) + "<br></div></body></html>");

    assertTrue(firstMentionsSecond(note, miscFile, false));
    assertTrue(firstMentionsSecond(note, miscFile, true ));

    // Cleanup

    note.getMainText().setHtml("");

    assertFalse(firstMentionsSecond(note, miscFile, false));
    assertFalse(firstMentionsSecond(note, miscFile, true ));
  }

//---------------------------------------------------------------------------

  @Test
  void testKeyWorkIndexUniting()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_WorkLabel label = db.createNewBlankRecord(hdtWorkLabel);

    assertTrue(db.keyWorkMentionerStream(work, true ).findAny().isEmpty());
    assertTrue(db.keyWorkMentionerStream(work, false).findAny().isEmpty());

    debate.getMainText().setKeyWorksFromList(List.of(new KeyWork(work)));
    label .getMainText().setKeyWorksFromList(List.of(new KeyWork(work)));

    assertTrue(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == debate));
    assertTrue(db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == debate));
    assertTrue(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == label ));
    assertTrue(db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == label ));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, label, ""));

    assertTrue (db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == debate));
    assertTrue (db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == debate));
    assertFalse(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == label ));  // Label is not the main spoke
    assertTrue (db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == label ));

    assertTrue (db.keyWorkMentionerStream(work, HDT_Debate.class).anyMatch(rec -> rec == debate));
    assertTrue (db.keyWorkMentionerStream(work, hdtDebate).anyMatch(rec -> rec == debate));
    assertFalse(db.keyWorkMentionerStream(work, hdtDebate).anyMatch(rec -> rec == label ));

    assertTrue (db.keyWorkMentionerStream(work, HDT_WorkLabel.class).anyMatch(rec -> rec == label));
    assertFalse(db.keyWorkMentionerStream(work, hdtWorkLabel).anyMatch(rec -> rec == debate));
    assertTrue (db.keyWorkMentionerStream(work, hdtWorkLabel).anyMatch(rec -> rec == label ));

    debate.getHub().disuniteRecord(hdtWorkLabel);

    assertTrue(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == debate));
    assertTrue(db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == debate));
    assertTrue(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == label ));
    assertTrue(db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == label ));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, label, ""));

    db.deleteRecord(debate);

    assertFalse(db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == debate));
    assertFalse(db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == debate));
    assertTrue (db.keyWorkMentionerStream(work, true ).anyMatch(rec -> rec == label ));
    assertTrue (db.keyWorkMentionerStream(work, false).anyMatch(rec -> rec == label ));
  }

//---------------------------------------------------------------------------

  @Test
  void testInvestigationMentionLogic()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);
    HDT_MiscFile miscFile = db.createNewBlankRecord(hdtMiscFile);
    HDT_Person person = db.createNewBlankRecord(hdtPerson);

    HDT_Investigation inv = db.createNewBlankRecord(hdtInvestigation);
    inv.person.set(person);
    HDT_Note note = null;

    try
    {
      inv.getMainText().setKeyWorksFromList(List.of(new KeyWork(work)));

      assertEquals(1, work.investigationSet().size());
      assertSame(inv, work.investigationSet().iterator().next());

      assertTrue(firstMentionsSecond(inv, work, false));
      assertTrue(firstMentionsSecond(inv, work, true ));

      List<HDT_RecordWithAuthors<? extends RecordAuthors>> list = inv.worksAndMiscFilesStream().toList();

      assertEquals(1, list.size());
      assertSame(work, list.getFirst());

      inv.getMainText().setKeyWorksFromList(List.of(new KeyWork(miscFile)));

      assertTrue (firstMentionsSecond(inv, miscFile, false));
      assertFalse(firstMentionsSecond(inv, work    , false));

      assertTrue (firstMentionsSecond(inv, miscFile, true));
      assertFalse(firstMentionsSecond(inv, work    , true));

      list = inv.worksAndMiscFilesStream().toList();
      assertEquals(1, list.size());
      assertSame(miscFile, list.getFirst());

      assertEquals(0, work.investigationSet().size());
      assertEquals(1, miscFile.investigationSet().size());
      assertSame(inv, miscFile.investigationSet().iterator().next());

      assertDoesNotThrow(() -> person.setSearchKey("abcde", true));

      note = db.createNewBlankRecord(hdtNote);

      note.getMainText().setHtml("abcdefg");

      assertFalse(firstMentionsSecond(note, inv, true ), "An investigation's mentioners should not include mentioners of its person.");
      assertFalse(firstMentionsSecond(note, inv, false), "An investigation's mentioners should not include mentioners of its person.");

      assertDoesNotThrow(() -> person.setSearchKey("", true));
      assertDoesNotThrow(() -> inv.setSearchKey("abcde", true));

      assertTrue(firstMentionsSecond(note, person, true ), "An persons's mentioners should include mentioners of its investigations.");
      assertTrue(firstMentionsSecond(note, person, false), "An persons's mentioners should include mentioners of its investigations.");
    }
    finally
    {
      if (note != null)
        note.getMainText().setHtml("");

      assertDoesNotThrow(() -> person.setSearchKey("", true));
      assertDoesNotThrow(() -> inv.setSearchKey("", true));
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testLabelMentionLogic()
  {
    HDT_Work work = db.createNewBlankRecord(hdtWork);
    HDT_MiscFile miscFile = db.createNewBlankRecord(hdtMiscFile);

    HDT_WorkLabel label  = db.createNewBlankRecord(hdtWorkLabel);

    label.getMainText().setKeyWorksFromList(List.of(new KeyWork(work)));

    assertEquals(1, work.labelStream().count());
    assertSame(label, work.labelStream().findFirst().orElse(null));

    assertTrue(firstMentionsSecond(label, work, false));

    assertTrue(firstMentionsSecond(label, work, true));

    List<HDT_RecordWithAuthors<? extends RecordAuthors>> list = label.worksAndMiscFilesStream().toList();

    assertEquals(1, list.size());
    assertSame(work, list.getFirst());

    label.getMainText().setKeyWorksFromList(List.of(new KeyWork(miscFile)));

    assertTrue (firstMentionsSecond(label, miscFile, false));
    assertFalse(firstMentionsSecond(label, work    , false));

    assertTrue (firstMentionsSecond(label, miscFile, true));
    assertFalse(firstMentionsSecond(label, work    , true));

    list = label.worksAndMiscFilesStream().toList();
    assertEquals(1, list.size());
    assertSame(miscFile, list.getFirst());

    assertEquals(0, work.labelStream().count());
    assertEquals(1, miscFile.labelStream().count());
    assertSame(label, miscFile.labelStream().findFirst().orElse(null));
  }

//---------------------------------------------------------------------------

  @Test
  void testDeleteMentioner()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));

    try
    {
      person.getMainText().setHtml("abcdefg");
      assertDoesNotThrow(() -> term.setSearchKey("abcde", true));

      assertTrue(firstMentionsSecond(person, term, false));

      db.deleteRecord(person);

      Set<HDT_Record> set = db.getMentionerSet(term, false);
      assertTrue(set.isEmpty());
    }
    finally
    {
      person.getMainText().setHtml("");
      assertDoesNotThrow(() -> term.setSearchKey("", true));
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testDeleteDisplayer()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(concept)));

    assertTrue(firstDisplaysSecond(person, concept));

    db.deleteRecord(person);

    assertTrue(hasNoDisplayers(concept));
  }

//---------------------------------------------------------------------------

  @Test
  void testDeleteDisplayed()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(concept)));

    assertTrue(firstDisplaysSecond(person, concept));

    db.deleteRecord(term);

    assertFalse(person.displayItemsStream().anyMatch(item -> item.record == concept), "Deleting the displayed record drops the display item");
    assertTrue(hasNoDisplayers(concept), "and takes the displayer out of the index");
  }

//---------------------------------------------------------------------------

  @Test
  void aConceptsOwnKeyMakesItsMentionersMentionersOfTheTerm()
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    try
    {
      assertDoesNotThrow(() -> concept.setSearchKey("efficient cause", true));
      assertTrue(term.getSearchKey().isBlank(), "The term itself has no key: only the concept is reachable");

      note.getMainText().setHtml("The efficient cause is the agent of change.");

      assertTrue(firstMentionsSecond(note, concept, false), "The note reaches the concept through the concept's own key");
      assertTrue(firstMentionsSecond(note, term   , false), "A mention of a concept counts as a mention of its term");
    }
    finally
    {
      db.deleteRecord(note);
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void aLinkThroughTheTermsKeyIsALinkToEveryConcept()
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept first  = term.concepts.getFirst(),
                second = addConceptWithSense(term);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    try
    {
      assertDoesNotThrow(() -> term.setSearchKey("zorvane", true));

      note.getMainText().setHtml("A note on zorvane.");

      assertTrue(firstMentionsSecond(note, term  , true ), "The note links to the term through the term's key");
      assertTrue(firstMentionsSecond(note, first , true ), "The term's key names the word, so the link counts for each of its concepts");
      assertTrue(firstMentionsSecond(note, second, true ), "The term's key names the word, so the link counts for each of its concepts");
      assertTrue(firstMentionsSecond(note, second, false), "and in any text as well as in the description");
    }
    finally
    {
      db.deleteRecord(note);
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void aConceptsOwnKeyIsALinkToThatConceptAlone()
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept first  = term.concepts.getFirst(),
                second = addConceptWithSense(term);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    try
    {
      assertDoesNotThrow(() -> term  .setSearchKey("zorvane" , true));
      assertDoesNotThrow(() -> second.setSearchKey("quelmish", true));

      note.getMainText().setHtml("A note on quelmish.");

      assertTrue (firstMentionsSecond(note, second, true), "The note links to the second concept through that concept's own key");
      assertTrue (firstMentionsSecond(note, term  , true), "A link to a concept counts as a link to its term");
      assertFalse(firstMentionsSecond(note, first , true), "but not as a link to the term's other concepts");
    }
    finally
    {
      db.deleteRecord(note);
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void aDefinitionNamingItsOwnTermIsNotAMention()
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst(),
                sibling = addConceptWithSense(term);

    try
    {
      assertDoesNotThrow(() -> term   .setSearchKey("zorvane" , true));
      assertDoesNotThrow(() -> sibling.setSearchKey("quelmish", true));

      concept.getMainText().setHtml("Zorvane is a placeholder word.");

      assertFalse(firstMentionsSecond(concept, term   , true ), "A definition that names its own term does not mention the term");
      assertFalse(firstMentionsSecond(concept, term   , false), "in the description or anywhere else");
      assertFalse(firstMentionsSecond(concept, concept, true ), "nor its own concept");
      assertFalse(firstMentionsSecond(concept, concept, false), "nor its own concept");
      assertFalse(firstMentionsSecond(concept, sibling, true ), "nor the term's other concepts");

      concept.getMainText().setHtml("Zorvane is not quelmish.");

      assertTrue (firstMentionsSecond(concept, sibling, true), "A definition that names a sibling through the sibling's own key mentions the sibling");
      assertFalse(firstMentionsSecond(concept, term   , true), "but is still not a mention of its own term");
    }
    finally
    {
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void aDescriptionNamingItsOwnRecordIsNotAMention()
  {
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);

    try
    {
      assertDoesNotThrow(() -> debate.setSearchKey("zorvane", true));

      debate.getMainText().setHtml("The zorvane debate.");

      assertFalse(firstMentionsSecond(debate, debate, true ), "A description that names its own record does not mention it");
      assertFalse(firstMentionsSecond(debate, debate, false), "in the description or anywhere else");
    }
    finally
    {
      db.deleteRecord(debate);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void aPersonNamingItsOwnInvestigationIsNotItsOwnMentioner()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Investigation inv = db.createNewBlankRecord(hdtInvestigation);
    inv.person.set(person);

    try
    {
      assertDoesNotThrow(() -> inv.setSearchKey("zorvane", true));

      person.getMainText().setHtml("Works on zorvane.");

      assertTrue (firstMentionsSecond(person, inv   , true), "The person's description links to its investigation");
      assertFalse(firstMentionsSecond(person, person, true), "but a person's mentioners, which include its investigations', do not include the person");
    }
    finally
    {
      db.deleteRecord(inv);
      db.deleteRecord(person);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void unitedRecordsAreNotMentionersOfEachOther()
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    try
    {
      assertDoesNotThrow(() -> term.setSearchKey("zorvane" , true));
      assertDoesNotThrow(() -> note.setSearchKey("quelmish", true));
      assertDoesNotThrow(() -> HDT_Hub.uniteRecords(concept, note, "Zorvane, or quelmish."));

      assertFalse(firstMentionsSecond(concept, note   , true), "United records share one text, so neither mentions the other");
      assertFalse(firstMentionsSecond(note   , concept, true), "United records share one text, so neither mentions the other");
      assertFalse(firstMentionsSecond(note   , term   , true), "A record united with a concept does not mention the concept's term");
    }
    finally
    {
      if (note.hasHub())
        note.getHub().disuniteRecord(hdtNote);

      db.deleteRecord(note);
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  /**
   * The flag that holds back new modified dates during a conversion holds back nothing else: a shared
   * text changed under it still reaches the mentions index for every member of the unity.
   */
  @Test
  void sharedTextChangedWithoutModifiedDatesUpdatesMentions() throws InterruptedException
  {
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    try
    {
      assertDoesNotThrow(() -> term.setSearchKey("brimquist", false, false, true));  // No rebuild of the index, which would find the mention itself
      assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, "Quelmish."));

      assertFalse(firstMentionsSecond(note, term, true), "The shared text does not mention the term yet");  // Also waits for any rebuild to finish

      Instant debateBefore = debate.getModifiedDate(),
              noteBefore   = note  .getModifiedDate();

      Thread.sleep(5);  // So that a new time stamp would be later than the old one

      db.runningConversion = true;

      try
      {
        note.getMainText().setHtml("Quelmish, or brimquist.");
      }
      finally
      {
        db.runningConversion = false;
      }

      assertTrue(firstMentionsSecond(note  , term, true), "The note's shared text now mentions the term");
      assertTrue(firstMentionsSecond(debate, term, true), "The debate's shared text now mentions the term");

      assertEquals(noteBefore  , note  .getModifiedDate(), "The note got a new modified date during a conversion");
      assertEquals(debateBefore, debate.getModifiedDate(), "The debate got a new modified date during a conversion");
    }
    finally
    {
      if (note.hasHub())
        note.getHub().disuniteRecord(hdtNote);

      db.deleteRecord(note);
      db.deleteRecord(debate);
      db.deleteRecord(term);
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testUniteAndDisuniteMentioner()
  {
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));

    try
    {
      note.getMainText().setHtml("abcdefg");
      assertDoesNotThrow(() -> term.setSearchKey("abcde", true));

      assertTrue(db.firstMentionsSecond(note, term, false, new MutableBoolean(false)));

      HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
      assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, note.getMainText().getHtml()));

      assertTrue(db.firstMentionsSecond(note  , term, false, new MutableBoolean(false)));
      assertTrue(db.firstMentionsSecond(debate, term, false, new MutableBoolean(false)));

      // A rebuild indexes the shared text through the members, never through the hub that holds it

      db.rebuildMentions();

      assertTrue (db.firstMentionsSecond(note           , term, false, new MutableBoolean(false)));
      assertTrue (db.firstMentionsSecond(debate         , term, false, new MutableBoolean(false)));
      assertFalse(db.firstMentionsSecond(debate.getHub(), term, false, new MutableBoolean(false)));

      assertTrue(debate.getHub().disuniteRecord(hdtDebate));

      assertTrue(db.firstMentionsSecond(note  , term, false, new MutableBoolean(false)));
      assertTrue(db.firstMentionsSecond(debate, term, false, new MutableBoolean(false)));

      db.deleteRecord(note);
      db.deleteRecord(debate);
    }
    finally
    {
      assertDoesNotThrow(() -> term.setSearchKey("", true));
    }
  }

//---------------------------------------------------------------------------

  @Test
  void testUniteAndDisuniteDisplayer()
  {
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Term term = HDT_Term.create(db.glossaries.getByID(1));
    HDT_Concept concept = term.concepts.getFirst();

    note.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(concept)));

    assertTrue(firstDisplaysSecond(note, concept));

    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));

    assertTrue(firstDisplaysSecond(debate, concept));
    assertTrue(firstDisplaysSecond(note  , concept));

    assertTrue(debate.getHub().disuniteRecord(hdtDebate));

    assertTrue(firstDisplaysSecond(debate, concept));
    assertTrue(firstDisplaysSecond(note  , concept));
  }

//---------------------------------------------------------------------------

  @Test
  void theMembersOfAUnityReportEachOthersDisplayers()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate)));

    assertTrue (indexSaysDisplays(person, debate));
    assertFalse(indexSaysDisplays(person, note));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));

    assertTrue(indexSaysDisplays(person, debate));
    assertTrue(indexSaysDisplays(person, note), "The person shows the text the note now shares, so the note reports the person too");
  }

//---------------------------------------------------------------------------

  @Test
  void aRecordLeavingAUnityKeepsItsDisplayersAndTheOthersLoseThem()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Concept concept = HDT_Term.create(db.glossaries.getByID(1)).concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate)));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));
    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(concept, note, ""));

    HDT_Hub hub = note.getHub();

    assertTrue(indexSaysDisplays(person, concept));

    assertTrue(hub.disuniteRecord(hdtDebate));
    assertEquals(2, hub.getSpokes().count(), "The note and the concept stay united");

    assertTrue (indexSaysDisplays(person, debate));
    assertFalse(indexSaysDisplays(person, note));
    assertFalse(indexSaysDisplays(person, concept));

    assertTrue(hub.disuniteRecord(hdtNote), "Dissolves the unity");

    assertTrue (indexSaysDisplays(person, debate));
    assertFalse(indexSaysDisplays(person, note));
    assertFalse(indexSaysDisplays(person, concept));
  }

//---------------------------------------------------------------------------

  @Test
  void aDisplayerAddedWhileUnitedFollowsTheRecordItNamesAfterASplit()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate)));

    assertTrue(indexSaysDisplays(person, note));

    assertTrue(debate.getHub().disuniteRecord(hdtDebate));

    assertTrue (indexSaysDisplays(person, debate));
    assertFalse(indexSaysDisplays(person, note));
  }

//---------------------------------------------------------------------------

  @Test
  void aDisplayerOfTwoMembersStaysWithBothWhenOneLeaves()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Concept concept = HDT_Term.create(db.glossaries.getByID(1)).concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate), new DisplayItem(note)));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));
    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(concept, note, ""));

    assertTrue(note.getHub().disuniteRecord(hdtDebate));

    assertTrue(indexSaysDisplays(person, debate));
    assertTrue(indexSaysDisplays(person, note));
    assertTrue(indexSaysDisplays(person, concept), "Still united with the note");
  }

//---------------------------------------------------------------------------

  @Test
  void deletingADisplayedMemberDropsItsDisplayersFromTheUnity()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Concept concept = HDT_Term.create(db.glossaries.getByID(1)).concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate)));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));
    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(concept, note, ""));

    db.deleteRecord(debate);

    assertEquals(2, note.getHub().getSpokes().count());
    assertFalse(person.displayItemsStream().anyMatch(item -> item.record == debate));
    assertFalse(indexSaysDisplays(person, note));
    assertFalse(indexSaysDisplays(person, concept));
  }

//---------------------------------------------------------------------------

  @Test
  void droppingADisplayItemAfterItsRecordLeftAUnityUnregistersIt()
  {
    HDT_Person person = db.createNewBlankRecord(hdtPerson);
    HDT_Debate debate = db.createNewBlankRecord(hdtDebate);
    HDT_Note note = db.createNewBlankRecord(hdtNote);
    HDT_Concept concept = HDT_Term.create(db.glossaries.getByID(1)).concepts.getFirst();

    person.getMainText().setDisplayItemsFromList(List.of(new DisplayItem(debate)));

    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(debate, note, ""));
    assertDoesNotThrow(() -> HDT_Hub.uniteRecords(concept, note, ""));
    assertTrue(note.getHub().disuniteRecord(hdtDebate));

    person.getMainText().setDisplayItemsFromList(List.of());

    assertFalse(indexSaysDisplays(person, debate));
    assertFalse(indexSaysDisplays(person, note));
    assertFalse(indexSaysDisplays(person, concept));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

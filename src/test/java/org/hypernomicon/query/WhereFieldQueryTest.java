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

import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.Query.ItemOperator.*;
import static org.hypernomicon.query.QueryTestRows.*;
import static org.hypernomicon.query.QueryType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.authors.RecordAuthor;
import org.hypernomicon.model.items.*;
import org.hypernomicon.model.records.*;
import org.hypernomicon.query.Query.ItemOperator;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.view.cellValues.HyperTableCell;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What each operator of "where field" selects, for each kind of field: text, a record's name, a person's
 * name, a date, a description, a pointer to one record, a pointer to several, a path's folder, authors,
 * true or false, and true, false or unset. Each case is one row on its own, run the way the Queries tab
 * runs it, and its expected records follow from what the operator says it does.
 */
class WhereFieldQueryTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<OneRowCase> cases = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Folder root = db.getRootFolder();

    HDT_Institution oscar = db.createNewBlankRecord(hdtInstitution);
    oscar.setName("Oscar Institute");

    HDT_Person lima = db.createNewBlankRecord(hdtPerson),
               mike = db.createNewBlankRecord(hdtPerson);

    lima.setName(new PersonName("Lima", "Papa"));
    lima.setWebURL("https://example.org/lima");
    lima.institutions.add(oscar);

    mike.setName(new PersonName("Mike", "Quebec"));

    HDT_Work alpha   = db.createNewBlankRecord(hdtWork),
             bravo   = db.createNewBlankRecord(hdtWork),
             charlie = db.createNewBlankRecord(hdtWork),
             delta   = db.createNewBlankRecord(hdtWork);

    alpha.setName("Alpha Ölbaum");
    alpha.setURL("https://example.org/alpha");
    alpha.setBibDate(BibliographicDate.fromYearStr("1999", false));
    alpha.getMainText().setHtml("kilo lima");
    alpha.getAuthors().add(lima);

    bravo.setName("Bravo");
    bravo.setBibDate(BibliographicDate.fromYearStr("2005", false));
    bravo.largerWork.set(alpha);
    bravo.getAuthors().add(mike);

    charlie.setName("Charlie");
    charlie.getAuthors().add(new RecordAuthor(charlie, new PersonName("November", "Nameonly"), Roles.AUTHOR, Ternary.Unset));  // An author with no person record

    delta.setName("Delta");

    HDT_MiscFile sierra  = db.createNewBlankRecord(hdtMiscFile),
                 tango   = db.createNewBlankRecord(hdtMiscFile),
                 uniform = db.createNewBlankRecord(hdtMiscFile),
                 victor  = db.createNewBlankRecord(hdtMiscFile),
                 whiskey = db.createNewBlankRecord(hdtMiscFile),
                 xray    = db.createNewBlankRecord(hdtMiscFile);

    sierra.setName("Sierra file");
    sierra.setAnnotated(true);
    tango .setName("Tango file");
    tango .setAnnotated(false);

    uniform.setName("Uniform file");
    uniform.work.set(charlie);          // A file's authors are its work's, here one with no person record
    victor .setName("Victor file");
    victor .work.set(delta);            // A work with no authors
    whiskey.setName("Whiskey file");
    whiskey.setAuthors(List.of(mike));  // No work, so its authors are its own
    xray   .setName("Xray file");
    xray   .setAuthors(List.of(lima));  // An author of its own from before it had a work, which no longer counts
    xray   .work.set(bravo);            // Its authors are its work's: Mike

    HDT_Argument yes   = db.createNewBlankRecord(hdtArgument),
                 no    = db.createNewBlankRecord(hdtArgument),
                 unset = db.createNewBlankRecord(hdtArgument);

    yes  .setName("Yes argument"  );
    no   .setName("No argument"   );
    unset.setName("Unset argument");
    yes  .setIsArgument(Ternary.True );
    no   .setIsArgument(Ternary.False);

    // Text

    addCase("Works where URL contains \"example\""          , qtWorks, tagWebURL, itemOpContain   , textCell("example"), Set.of(alpha));
    addCase("Works where URL contains \"EXAMPLE\""          , qtWorks, tagWebURL, itemOpContain   , textCell("EXAMPLE"), Set.of(alpha));
    addCase("Works where URL contains blank text"           , qtWorks, tagWebURL, itemOpContain   , textCell("  "     ), Set.of());
    addCase("Works where URL doesn't contain \"alpha\""     , qtWorks, tagWebURL, itemOpNotContain, textCell("alpha"  ), allExcept(hdtWork, alpha));
    addCase("Works where URL is exactly the alpha URL"      , qtWorks, tagWebURL, itemOpEqualTo   , textCell(" https://EXAMPLE.org/alpha "), Set.of(alpha));
    addCase("Works where URL is not the alpha URL"          , qtWorks, tagWebURL, itemOpNotEqualTo, textCell("https://example.org/alpha")  , allExcept(hdtWork, alpha));
    addCase("Works where URL is empty"                      , qtWorks, tagWebURL, itemOpEmpty     , blankCell()        , allExcept(hdtWork, alpha));
    addCase("Works where URL is not empty"                  , qtWorks, tagWebURL, itemOpNotEmpty  , blankCell()        , Set.of(alpha));

    // A record's name, with a letter that has a diacritic

    addCase("Works where Title contains \"olbaum\""         , qtWorks, tagTitle , itemOpContain   , textCell("olbaum"      ), Set.of(alpha));
    addCase("Works where Title contains \"Ölbaum\""         , qtWorks, tagTitle , itemOpContain   , textCell("Ölbaum"      ), Set.of(alpha));
    addCase("Works where Title is exactly \"alpha olbaum\"" , qtWorks, tagTitle , itemOpEqualTo   , textCell("alpha olbaum"), Set.of(alpha));

    // A person's name

    addCase("People where Last name contains \"papa\""      , qtPersons, tagLastName , itemOpContain, textCell("papa"), Set.of(lima));
    addCase("People where First name is exactly \"mike\""   , qtPersons, tagFirstName, itemOpEqualTo, textCell("mike"), Set.of(mike));

    // A date

    addCase("Works where Date contains \"1999\""            , qtWorks, tagBibDate, itemOpContain , textCell("1999"), Set.of(alpha));
    addCase("Works where Date is exactly \"2005\""          , qtWorks, tagBibDate, itemOpEqualTo , textCell("2005"), Set.of(bravo));
    addCase("Works where Date is empty"                     , qtWorks, tagBibDate, itemOpEmpty   , blankCell()     , Set.of(charlie, delta));
    addCase("Works where Date is not empty"                 , qtWorks, tagBibDate, itemOpNotEmpty, blankCell()     , Set.of(alpha, bravo));

    // A description

    addCase("Works where Description contains \"kilo\""        , qtWorks, tagMainText   , itemOpContain   , textCell("kilo"), Set.of(alpha));
    addCase("Works where Description doesn't contain \"kilo\"" , qtWorks, tagMainText   , itemOpNotContain, textCell("kilo"), allExcept(hdtWork, alpha));
    addCase("Works where Description is empty"                 , qtWorks, tagMainText   , itemOpEmpty     , blankCell()     , allExcept(hdtWork, alpha));

    // A pointer to one record

    addCase("Works where Larger work is or includes Alpha"  , qtWorks, tagLargerWork, itemOpEqualTo   , recordCell(alpha), Set.of(bravo));
    addCase("Works where Larger work excludes Alpha"        , qtWorks, tagLargerWork, itemOpNotEqualTo, recordCell(alpha), allExcept(hdtWork, bravo));
    addCase("Works where Larger work contains \"alpha\""    , qtWorks, tagLargerWork, itemOpContain   , textCell("alpha"), Set.of(bravo));
    addCase("Works where Larger work is empty"              , qtWorks, tagLargerWork, itemOpEmpty     , blankCell()      , allExcept(hdtWork, bravo));
    addCase("Works where Larger work is not empty"          , qtWorks, tagLargerWork, itemOpNotEmpty  , blankCell()      , Set.of(bravo));

    // A path's folder: the root folder has none, though its path is never empty

    addCase("Folders where Parent folder is empty"          , qtFolders, tagParentFolder, itemOpEmpty   , blankCell(), Set.of(root));
    addCase("Folders where Parent folder is not empty"      , qtFolders, tagParentFolder, itemOpNotEmpty, blankCell(), allExcept(hdtFolder, root));

    // A pointer to several records

    addCase("People where Institution is or includes Oscar" , qtPersons, tagInstitution, itemOpEqualTo   , recordCell(oscar), Set.of(lima));
    addCase("People where Institution excludes Oscar"       , qtPersons, tagInstitution, itemOpNotEqualTo, recordCell(oscar), allExcept(hdtPerson, lima));
    addCase("People where Institution contains \"oscar\""   , qtPersons, tagInstitution, itemOpContain   , textCell("oscar"), Set.of(lima));
    addCase("People where Institution is empty"             , qtPersons, tagInstitution, itemOpEmpty     , blankCell()      , allExcept(hdtPerson, lima));

    // Authors, one of whom has no person record

    addCase("Works where Author is or includes Lima"        , qtWorks, tagAuthor, itemOpEqualTo   , recordCell(lima)    , Set.of(alpha));
    addCase("Works where Author excludes Lima"              , qtWorks, tagAuthor, itemOpNotEqualTo, recordCell(lima)    , allExcept(hdtWork, alpha));
    addCase("Works where Author contains \"papa\""          , qtWorks, tagAuthor, itemOpContain   , textCell("papa")    , Set.of(alpha));
    addCase("Works where Author contains \"nameonly\""      , qtWorks, tagAuthor, itemOpContain   , textCell("nameonly"), Set.of(charlie));
    addCase("Works where Author is empty"                   , qtWorks, tagAuthor, itemOpEmpty     , blankCell()         , Set.of(delta));
    addCase("Works where Author is not empty"               , qtWorks, tagAuthor, itemOpNotEmpty  , blankCell()         , Set.of(alpha, bravo, charlie));

    // A misc. file's authors: its work's when it has one, otherwise its own

    addCase("Misc. files where Author is or includes Mike"  , qtFiles, tagAuthor, itemOpEqualTo   , recordCell(mike)  , Set.of(whiskey, xray));
    addCase("Misc. files where Author excludes Mike"        , qtFiles, tagAuthor, itemOpNotEqualTo, recordCell(mike)  , allExcept(hdtMiscFile, whiskey, xray));
    addCase("Misc. files where Author is or includes Lima"  , qtFiles, tagAuthor, itemOpEqualTo   , recordCell(lima)  , Set.of());
    addCase("Misc. files where Author contains \"quebec\""  , qtFiles, tagAuthor, itemOpContain   , textCell("quebec"), Set.of(whiskey, xray));
    addCase("Misc. files where Author is empty"             , qtFiles, tagAuthor, itemOpEmpty     , blankCell()       , allExcept(hdtMiscFile, uniform, whiskey, xray));
    addCase("Misc. files where Author is not empty"         , qtFiles, tagAuthor, itemOpNotEmpty  , blankCell()       , Set.of(uniform, whiskey, xray));

    // True or false

    addCase("Misc. files where Annotated is true"           , qtFiles, tagAnnotated, itemOpTrue , blankCell(), Set.of(sierra));
    addCase("Misc. files where Annotated is false"          , qtFiles, tagAnnotated, itemOpFalse, blankCell(), allExcept(hdtMiscFile, sierra));

    // True, false or unset

    addCase("Arguments where Is argument is true"           , qtArguments, tagIsArgument, itemOpTrue    , blankCell(), Set.of(yes));
    addCase("Arguments where Is argument is false"          , qtArguments, tagIsArgument, itemOpFalse   , blankCell(), Set.of(no));
    addCase("Arguments where Is argument is empty"          , qtArguments, tagIsArgument, itemOpEmpty   , blankCell(), Set.of(unset));
    addCase("Arguments where Is argument is not empty"      , qtArguments, tagIsArgument, itemOpNotEmpty, blankCell(), Set.of(yes, no));

    // Any records: only works, people and institutions have a URL field, and a record whose type lacks
    // the field is selected by no operator. Every record has a name.

    addCase("Any records where URL contains \"example\""      , qtAllRecords, tagWebURL, itemOpContain   , textCell("example"), Set.of(alpha, lima));
    addCase("Any records where URL doesn't contain \"alpha\"" , qtAllRecords, tagWebURL, itemOpNotContain, textCell("alpha"  ), allExcept(List.of(hdtWork, hdtPerson, hdtInstitution), alpha));
    addCase("Any records where URL is not the alpha URL"      , qtAllRecords, tagWebURL, itemOpNotEqualTo, textCell("https://example.org/alpha"), allExcept(List.of(hdtWork, hdtPerson, hdtInstitution), alpha));
    addCase("Any records where URL is empty"                  , qtAllRecords, tagWebURL, itemOpEmpty     , blankCell()        , allExcept(List.of(hdtWork, hdtPerson, hdtInstitution), alpha, lima));
    addCase("Any records where URL is not empty"              , qtAllRecords, tagWebURL, itemOpNotEmpty  , blankCell()        , Set.of(alpha, lima));
    addCase("Any records where Name contains \"papa\""        , qtAllRecords, tagName  , itemOpContain   , textCell("papa"   ), Set.of(lima));
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static void addCase(String description, QueryType queryType, Tag tag, ItemOperator operator, HyperTableCell op3, Set<HDT_Record> expected)
  {
    cases.add(new OneRowCase(description, whereFieldRow(queryType, tag, operator, op3), expected));
  }

//---------------------------------------------------------------------------

  @Test
  void eachOperatorSelectsTheRecordsItDescribes() throws CancelledTaskException, HyperDataException
  {
    assertEquals(List.of(), failures(cases));
  }

//---------------------------------------------------------------------------

}

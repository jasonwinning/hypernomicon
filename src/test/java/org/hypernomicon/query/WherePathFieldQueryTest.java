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
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.query.Query.ItemOperator;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.view.cellValues.HyperTableCell;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What each operator of "where field" selects on the fields of a record's path: a misc. file's or work
 * file's folder and file name, a folder's parent folder and own name, and a person's picture folder and
 * picture. A folder field points to the folder record, and its text is the folder's path relative to the
 * database's root ("&lt;Root&gt;" for the root folder); a name field is text. The paths are only recorded in
 * the database, so nothing needs to exist on disk. Each case is one row on its own, run the way the Queries
 * tab runs it.
 */
class WherePathFieldQueryTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<OneRowCase> cases = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Folder root        = db.getRootFolder(),
               quokka      = db.createNewBlankRecord(hdtFolder),
               zephyrNotes = db.createNewBlankRecord(hdtFolder),
               wombat      = db.createNewBlankRecord(hdtFolder);

    quokka     .getPath().assign(root  , FilePath.of("Quokka"          ));
    zephyrNotes.getPath().assign(quokka, FilePath.of("Zephyr notes"    ));
    wombat     .getPath().assign(root  , FilePath.of("Wombat portraits"));

    HDT_MiscFile zephyrReport = newMiscFile("Zephyr report", quokka     , "zephyr report.pdf"),
                 inner        = newMiscFile("Inner file"   , zephyrNotes, "inner.txt"        ),
                 atRoot       = newMiscFile("Root file"    , root       , "atroot.txt"       ),
                 noPath       = newMiscFile("No path"      , null       , null               );

    HDT_WorkFile chapter = db.createNewBlankRecord(hdtWorkFile);
    chapter.getPath().assign(quokka, FilePath.of("chapter.pdf"));

    HDT_Person withPicture = db.createNewBlankRecord(hdtPerson),
               noPicture   = db.createNewBlankRecord(hdtPerson);

    withPicture.setName(new PersonName("Lima", "Papa"  ));
    noPicture  .setName(new PersonName("Mike", "Quebec"));
    withPicture.getPath().assign(wombat, FilePath.of("portrait.jpg"));

    // A misc. file's file name is text

    addCase("Misc. files where File name contains \"zephyr\""             , qtFiles, tagFileName, itemOpContain   , textCell("zephyr"           ), Set.of(zephyrReport));
    addCase("Misc. files where File name is exactly \"ZEPHYR REPORT.PDF\"", qtFiles, tagFileName, itemOpEqualTo   , textCell("ZEPHYR REPORT.PDF"), Set.of(zephyrReport));
    addCase("Misc. files where File name doesn't contain \"zephyr\""      , qtFiles, tagFileName, itemOpNotContain, textCell("zephyr"           ), allExcept(hdtMiscFile, zephyrReport));
    addCase("Misc. files where File name is empty"                        , qtFiles, tagFileName, itemOpEmpty     , blankCell()                  , allExcept(hdtMiscFile, zephyrReport, inner, atRoot));

    // A misc. file's folder points to the folder record. "Is or includes" means the folder itself,
    // while the text is the folder's whole relative path, so it also names the folders above it.

    addCase("Misc. files where Folder is or includes Quokka"   , qtFiles, tagFolder, itemOpEqualTo   , recordCell(quokka), Set.of(zephyrReport));
    addCase("Misc. files where Folder excludes Quokka"         , qtFiles, tagFolder, itemOpNotEqualTo, recordCell(quokka), allExcept(hdtMiscFile, zephyrReport));
    addCase("Misc. files where Folder contains \"quokka\""     , qtFiles, tagFolder, itemOpContain   , textCell("quokka"), Set.of(zephyrReport, inner));
    addCase("Misc. files where Folder contains \"root\""       , qtFiles, tagFolder, itemOpContain   , textCell("root"  ), Set.of(atRoot));
    addCase("Misc. files where Folder is empty"                , qtFiles, tagFolder, itemOpEmpty     , blankCell()       , Set.of(noPath));
    addCase("Misc. files where Folder is not empty"            , qtFiles, tagFolder, itemOpNotEmpty  , blankCell()       , Set.of(zephyrReport, inner, atRoot));

    // Any records: misc. files and work files share the folder field; a folder's own field is its
    // parent folder, and a person's is the picture folder

    addCase("Any records where Folder is or includes Quokka"   , qtAllRecords, tagFolder  , itemOpEqualTo, recordCell(quokka), Set.of(zephyrReport, chapter));
    addCase("Any records where File name contains \"zephyr\""  , qtAllRecords, tagFileName, itemOpContain, textCell("zephyr"), Set.of(zephyrReport, zephyrNotes));

    // A folder's parent folder and its own name

    addCase("Folders where Parent folder is or includes Quokka"  , qtFolders, tagParentFolder, itemOpEqualTo, recordCell(quokka)      , Set.of(zephyrNotes));
    addCase("Folders where File name is exactly \"zephyr notes\"", qtFolders, tagFileName    , itemOpEqualTo, textCell("zephyr notes"), Set.of(zephyrNotes));

    // A person's picture and its folder

    addCase("People where Picture contains \"portrait\""                 , qtPersons, tagPicture      , itemOpContain, textCell("portrait"), Set.of(withPicture));
    addCase("People where Picture folder is or includes Wombat portraits", qtPersons, tagPictureFolder, itemOpEqualTo, recordCell(wombat)  , Set.of(withPicture));
    addCase("People where Picture is empty"                              , qtPersons, tagPicture      , itemOpEmpty  , blankCell()         , allExcept(hdtPerson, withPicture));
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

  /** A misc. file record whose path is the file name in the folder, or with no path if the folder is null */
  private static HDT_MiscFile newMiscFile(String name, HDT_Folder folder, String fileName)
  {
    HDT_MiscFile miscFile = TestHyperDB.instance().createNewBlankRecord(hdtMiscFile);
    miscFile.setName(name);

    if (folder != null)
      miscFile.getPath().assign(folder, FilePath.of(fileName));

    return miscFile;
  }

//---------------------------------------------------------------------------

  @Test
  void eachOperatorSelectsTheRecordsItDescribes() throws CancelledTaskException, HyperDataException
  {
    assertEquals(List.of(), failures(cases));
  }

//---------------------------------------------------------------------------

}

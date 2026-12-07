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

import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.query.QueryTestRows.*;
import static org.hypernomicon.query.QueryType.*;
import static org.hypernomicon.query.WorkQueries.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.*;

import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.Exceptions.HyperDataException;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.items.PersonName;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.records.SimpleRecordTypes.WorkTypeEnum;
import org.hypernomicon.query.QueryTestRows.OneRowCase;
import org.hypernomicon.util.file.FilePath;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * What the work queries without operands select: "likely edited volumes", works whose people are listed as
 * authors although child works are by others; and works in a PDF shared with other works that do not say
 * which pages are theirs. Each case is one row on its own, run the way the Queries tab runs it.
 */
class WorkQueriesTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<OneRowCase> cases = new ArrayList<>();

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB db = TestHyperDB.instance();

    HDT_Person lima = db.createNewBlankRecord(hdtPerson),
               mike = db.createNewBlankRecord(hdtPerson);

    lima.setName(new PersonName("Lima", "Papa"  ));
    mike.setName(new PersonName("Mike", "Quebec"));

    // Likely edited volumes: a book whose listed people include an author, with a child work by someone
    // else, is flagged. A book whose people are its editors, a book whose child works are by its own
    // author, a paper, and a book with no people are not.

    HDT_Work authoredVolume = newWork("Authored volume", WorkTypeEnum.wtBook , lima),
             editedVolume   = newWork("Edited volume"  , WorkTypeEnum.wtBook , lima),
             monograph      = newWork("Monograph"      , WorkTypeEnum.wtBook , lima),
             paper          = newWork("Paper"          , WorkTypeEnum.wtPaper, lima),
             noPeople       = newWork("No people"      , WorkTypeEnum.wtBook),
             untyped        = newWork("Untyped volume" , null                , lima);

    editedVolume.setPersonRoles(lima, Roles.EDITOR);

    newWork("Chapter by Mike in the authored volume", null, mike).largerWork.set(authoredVolume);
    newWork("Chapter by Mike in the edited volume"  , null, mike).largerWork.set(editedVolume);
    newWork("Chapter by Lima in the monograph"      , null, lima).largerWork.set(monograph);
    newWork("Section by Mike in the paper"          , null, mike).largerWork.set(paper);
    newWork("Chapter by Mike in no people's volume" , null, mike).largerWork.set(noPeople);
    newWork("Chapter by Mike in the untyped volume" , null, mike).largerWork.set(untyped);

    cases.add(new OneRowCase("Likely edited volumes", row(qtWorks, QUERY_LIKELY_EDITED_VOLS), Set.of(authoredVolume, untyped)));

    // Missing page numbers: on a PDF a volume shares with its chapters, a chapter without page numbers is
    // flagged but the volume is not; on a PDF two unrelated works share, the one missing either page
    // number is flagged; a PDF with one work, and a shared file that is not a PDF, are not.

    HDT_WorkFile volumePdf    = newWorkFile("volume.pdf"),
                 sharedPdf    = newWorkFile("shared.pdf"),
                 startOnlyPdf = newWorkFile("start-only.PDF"),
                 singlePdf    = newWorkFile("single.pdf"),
                 sharedText   = newWorkFile("shared.txt");

    HDT_Work volume       = newWork("Volume"                  , null),
             pagedChapter = newWork("Chapter with pages"      , null),
             bareChapter  = newWork("Chapter without pages"   , null),
             paged        = newWork("Work with pages"         , null),
             unpaged      = newWork("Work without pages"      , null),
             startOnly    = newWork("Work with a start page"  , null),
             otherPaged   = newWork("Other work with pages"   , null),
             alone        = newWork("Work alone in its PDF"   , null),
             textOne      = newWork("First work in text file" , null),
             textTwo      = newWork("Second work in text file", null);

    addToFile(volumePdf   , volume, pagedChapter, bareChapter);
    addToFile(sharedPdf   , paged, unpaged);
    addToFile(startOnlyPdf, startOnly, otherPaged);
    addToFile(singlePdf   , alone);
    addToFile(sharedText  , textOne, textTwo);

    pagedChapter.largerWork.set(volume);
    bareChapter .largerWork.set(volume);

    setPages(pagedChapter, volumePdf, 5, 9);
    setPages(paged       , sharedPdf, 1, 4);
    setPages(otherPaged  , startOnlyPdf, 10, 12);

    startOnly.setStartPageNum(startOnlyPdf, 3);

    cases.add(new OneRowCase("Works in a PDF with other works, missing page numbers", row(qtWorks, QUERY_WORK_NEEDING_PAGE_NUMBERS),
                             Set.of(bareChapter, unpaged, startOnly)));
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave none of the records created here for the next test class
  }

//---------------------------------------------------------------------------

  private static void addToFile(HDT_WorkFile workFile, HDT_Work... works) { List.of(works).forEach(work -> work.addWorkFile(workFile.getID())); }

  private static void setPages(HDT_Work work, HDT_WorkFile workFile, int startPage, int endPage)
  {
    work.setStartPageNum(workFile, startPage);
    work.setEndPageNum  (workFile, endPage  );
  }

//---------------------------------------------------------------------------

  private static HDT_Work newWork(String title, WorkTypeEnum workType, HDT_Person... authors)
  {
    HDT_Work work = TestHyperDB.instance().createNewBlankRecord(hdtWork);
    work.setName(title);

    if (workType != null)
      work.setWorkType(workType);

    for (HDT_Person author : authors)
      work.getAuthors().add(author);

    return work;
  }

//---------------------------------------------------------------------------

  /** A work file record whose path is the given name in the database's root folder; the file need not exist */
  private static HDT_WorkFile newWorkFile(String fileName)
  {
    TestHyperDB db = TestHyperDB.instance();
    HDT_WorkFile workFile = db.createNewBlankRecord(hdtWorkFile);

    workFile.getPath().assign(db.getRootFolder(), FilePath.of(fileName));

    return workFile;
  }

//---------------------------------------------------------------------------

  @Test
  void eachQuerySelectsTheWorksItDescribes() throws CancelledTaskException, HyperDataException
  {
    assertEquals(List.of(), failures(cases));
  }

//---------------------------------------------------------------------------

}

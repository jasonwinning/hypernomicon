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

package org.hypernomicon.bib.zotero;

import static org.hypernomicon.bib.data.BibField.BibFieldEnum.*;
import static org.hypernomicon.bib.data.EntryType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.List;
import java.util.stream.Stream;

import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.bib.data.*;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.util.json.JsonObj;

import org.junit.jupiter.api.*;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

//---------------------------------------------------------------------------

/**
 * Each Zotero item type stores its container title (the journal, book, encyclopedia, proceedings,
 * website, and so on) under a key of its own. These tests check that the container title is read
 * from the key it is written to, so that copying an entry's data out and back leaves it unchanged.
 */
class ZoteroContainerTitleTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String CONTAINER_TITLE = "Example Container Title",
                              OTHER_TITLE     = "Another Container Title",
                              SERIES_TITLE    = "Example Series Title";

  private static TestHyperDB db;
  private static ZoteroWrapper zWrapper;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
    zWrapper = assertDoesNotThrow(() -> db.linkBibLibrary(LibraryType.ltZotero, ""));
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave neither the linked library nor the works created here for the next test class
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Every item type whose template has a container title, with the key the title is stored under
   */
  static Stream<Arguments> containerTitleKeys()
  {
    return Stream.of
    (
      Arguments.of(etAudioRecording     , "seriesTitle"      ),
      Arguments.of(etBlogPost           , "blogTitle"        ),
      Arguments.of(etBookChapter        , "bookTitle"        ),
      Arguments.of(etConferencePaper    , "proceedingsTitle" ),
      Arguments.of(etDictionaryEntry    , "dictionaryTitle"  ),
      Arguments.of(etEncyclopediaArticle, "encyclopediaTitle"),
      Arguments.of(etForumPost          , "forumTitle"       ),
      Arguments.of(etJournalArticle     , "publicationTitle" ),
      Arguments.of(etMagazineArticle    , "publicationTitle" ),
      Arguments.of(etMap                , "seriesTitle"      ),
      Arguments.of(etNewspaperArticle   , "publicationTitle" ),
      Arguments.of(etPodcast            , "seriesTitle"      ),
      Arguments.of(etRadioBroadcast     , "programTitle"     ),
      Arguments.of(etReport             , "seriesTitle"      ),
      Arguments.of(etSoftware           , "seriesTitle"      ),
      Arguments.of(etTVBroadcast        , "programTitle"     ),
      Arguments.of(etVideoRecording     , "seriesTitle"      ),
      Arguments.of(etWebPage            , "websiteTitle"     )
    );
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static ZoteroItem newItem(EntryType entryType, String key, String value)
  {
    JsonObj jData = assertDoesNotThrow(() -> ZoteroWrapper.getTemplateInitIfNecessary(entryType));

    jData.put(key, value);

    return ZoteroItem.createForUnitTest(zWrapper, jData);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String storedValue(ZoteroItem item, String key, boolean forUploadToServer)
  {
    return item.exportStandaloneJsonObj(forUploadToServer).getObj("data").getStrSafe(key);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Copy the data into a GUIBibData and back, as accepting the Work dialog does
   */
  private static void copyThroughWorkDialogData(BibData bd)
  {
    bd.copyAllFieldsFrom(new GUIBibData(bd), false, false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @ParameterizedTest
  @MethodSource("containerTitleKeys")
  void containerTitleIsReadFromTheKeyItIsWrittenTo(EntryType entryType, String key)
  {
    ZoteroItem item = newItem(entryType, key, CONTAINER_TITLE);

    assertEquals(List.of(CONTAINER_TITLE), item.getMultiStr(bfContainerTitle));

    item.setMultiStr(bfContainerTitle, List.of(OTHER_TITLE));

    assertEquals(OTHER_TITLE, storedValue(item, key, false));
    assertEquals(List.of(OTHER_TITLE), item.getMultiStr(bfContainerTitle));
  }

//---------------------------------------------------------------------------

  /**
   * Accepting the Work dialog for a work linked to an encyclopedia article copies the entry's data
   * into the dialog's data and back. The container title must survive that, both in the entry and
   * in what would be uploaded to the server.
   */
  @Test
  void workDialogCopyKeepsEncyclopediaTitle()
  {
    ZoteroItem item = newItem(etEncyclopediaArticle, "encyclopediaTitle", CONTAINER_TITLE);
    HDT_Work work = db.createWorkForEntry(item);

    copyThroughWorkDialogData(work.getBibData());

    assertEquals(CONTAINER_TITLE, storedValue(item, "encyclopediaTitle", false));
    assertEquals(CONTAINER_TITLE, storedValue(item, "encyclopediaTitle", true ));
    assertTrue(item.isSynced());
  }

//---------------------------------------------------------------------------

  /**
   * A journal article's template has a series title as well as its publication title. The series
   * title is not the container title: it is not read as one, and copying the entry's data through
   * the Work dialog's data must not copy it into the publication title.
   */
  @Test
  void seriesTitleOfJournalArticleIsNotItsContainerTitle()
  {
    ZoteroItem item = newItem(etJournalArticle, "seriesTitle", SERIES_TITLE);

    assertEquals(List.of(), item.getMultiStr(bfContainerTitle));

    HDT_Work work = db.createWorkForEntry(item);

    copyThroughWorkDialogData(work.getBibData());

    assertEquals(""          , storedValue(item, "publicationTitle", false));
    assertEquals(SERIES_TITLE, storedValue(item, "seriesTitle"     , false));
  }

//---------------------------------------------------------------------------

  /**
   * The container title is read from the first key in ZoteroItem.titleKeyList that the item type's
   * template has. That is only right if no template has two of those keys, except a series title
   * alongside the real container title (as a journal article has); the series title is last in the
   * list so that it never wins.
   */
  @Test
  void noTemplateHasTwoContainerTitleKeys()
  {
    assertEquals("seriesTitle", ZoteroItem.titleKeyList.getLast());

    for (EntryType entryType : zWrapper.getEntryTypeMap().keySet())
    {
      JsonObj template = assertDoesNotThrow(() -> ZoteroWrapper.getTemplateInitIfNecessary(entryType));

      List<String> keys = ZoteroItem.titleKeyList.stream().filter(key -> (key.equals("seriesTitle") == false) && template.containsKey(key)).toList();

      assertTrue(keys.size() <= 1, () -> entryType + " has more than one container title key: " + keys);
    }
  }

//---------------------------------------------------------------------------

}

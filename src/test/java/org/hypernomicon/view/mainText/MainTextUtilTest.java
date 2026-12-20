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

package org.hypernomicon.view.mainText;

import static org.hypernomicon.view.mainText.MainTextUtil.*;

import static org.junit.jupiter.api.Assertions.*;

import java.util.List;

import org.jsoup.Jsoup;
import org.jsoup.nodes.Document;
import org.jsoup.nodes.Element;

import org.junit.jupiter.api.*;

import org.hypernomicon.model.TestHyperDB;

//---------------------------------------------------------------------------

class MainTextUtilTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    TestHyperDB.instance();  // The HTML made for plain text has a style tag built from the database's settings
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();
  }

//---------------------------------------------------------------------------

  @Test
  void plainTextInAngleBracketsShowsAsTyped()
  {
    Document doc = Jsoup.parse(prepHtmlForDisplay("Write to <alpha@bravo.org> about <charlie>"));

    assertEquals(List.of("Write to <alpha@bravo.org> about <charlie>"), doc.select("p").eachText());
    assertTrue(doc.select("p *").isEmpty(), "The text in angle brackets is not read as a tag");
  }

//---------------------------------------------------------------------------

  @Test
  void plainTextKeepsItsLinesBlankLinesAndTabs()
  {
    Document doc = Jsoup.parse(prepHtmlForDisplay("delta & echo\n\nfoxtrot\tgolf"));
    List<Element> paragraphs = doc.select("p");

    assertEquals(3, paragraphs.size());
    assertEquals("delta & echo", paragraphs.get(0).text());
    assertEquals(1, paragraphs.get(1).select("br").size());
    assertEquals(1, paragraphs.get(2).select("span.Apple-tab-span").size());
    assertEquals("foxtrot golf", paragraphs.get(2).text());
  }

//---------------------------------------------------------------------------

  @Test
  void emptyPlainTextIsOneEmptyLine()
  {
    Document doc = Jsoup.parse(prepHtmlForDisplay(""));

    assertEquals(1, doc.select("p").size());
    assertEquals(1, doc.select("p > br").size());
  }

//---------------------------------------------------------------------------

  @Test
  void textOfPlainTextKeepsItsAngleBrackets()
  {
    assertEquals("hotel <india> juliet", extractTextFromHTML("hotel <india> juliet"));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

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

import static org.junit.jupiter.api.Assertions.*;

import org.hypernomicon.model.items.BibliographicDate;

import org.junit.jupiter.api.Test;

//---------------------------------------------------------------------------

class ZoteroDateTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Test
  void fromUserStrTest()
  {

  //---------------------------------------------------------------------------

    BibliographicDate bibDate = BibliographicDate.fromUserStr(null);

    assertEquals(BibliographicDate.EMPTY_DATE, bibDate, "Should return empty date object for null input string");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("");

    assertEquals(BibliographicDate.EMPTY_DATE, bibDate, "Should return empty date object for empty input string");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr(" ");

    assertEquals(BibliographicDate.EMPTY_DATE, bibDate, "Should return empty date object for blank input string");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("June 26, 2010");
    String msg = "Should parse English month before date";

    assertEquals(6, bibDate.month, msg);
    assertEquals(26, bibDate.day, msg);
    assertEquals(2010, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("2010", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("26 June 2010");
    msg = "Should parse English month after date";

    assertEquals(6, bibDate.month, msg);
    assertEquals(26, bibDate.day, msg);
    assertEquals(2010, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("2010", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

    msg = "Should parse two- and three-digit dates with leading zeros";

    bibDate = BibliographicDate.fromUserStr("001");
    assertEquals(1, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("1", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("0001");
    assertEquals(1, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("1", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("012");
    assertEquals(12, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("12", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("0012");
    assertEquals(12, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("12", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("0123");
    assertEquals(123, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("123", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("01/01/08");
    assertEquals(2008, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("2008", bibDate.year.rawValue, msg);   // Always convert raw numeric value to match full parsed value

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("1/1/68");

    assertEquals(1968, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), "Should parse two-digit year greater than current year as previous century");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("1/1/19");

    assertEquals(2019, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), "Should parse two-digit year less than or equal to current year as current century");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("1/1/00");

    assertEquals(2000, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), "Should parse two-digit year 00 as current century");

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("1/1/0000");
    msg = "Should not read a four-digit year of zero as a year";

    assertFalse(bibDate.hasYear(), msg);
    assertEquals(0, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("8/2020");

    msg = "Should parse one-digit month and four-digit year";

    assertEquals(8, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(2020, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("08/2020");

    msg = "Should parse two-digit month with leading zero and four-digit year";

    assertEquals(8, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(2020, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("1");

    msg = "Should parse string with just month number";

    assertEquals(1, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(0, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    bibDate = BibliographicDate.fromUserStr("25");

    msg = "Should parse string with just day number";

    assertEquals(0, bibDate.month, msg);
    assertEquals(25, bibDate.day, msg);
    assertEquals(0, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("\u56db\u6708 26, 2010", "zh-CN");
    bibDate = new BibliographicDate(zoteroDate.getDay(), zoteroDate.getMonth(), zoteroDate.getRawYear(), false);

    msg = "Should parse Chinese month";

    assertEquals(4, bibDate.month, msg);
    assertEquals(26, bibDate.day, msg);
    assertEquals(2010, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    msg = "Should parse date with day suffix";

    bibDate = BibliographicDate.fromUserStr("Jun 5th, 2012");
    assertEquals(6, bibDate.month, msg);
    assertEquals(5, bibDate.day, msg);
    assertEquals(2012, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

    bibDate = BibliographicDate.fromUserStr("August 3rd, 2012");
    assertEquals(8, bibDate.month, msg);
    assertEquals(3, bibDate.day, msg);
    assertEquals(2012, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

    bibDate = BibliographicDate.fromUserStr("Sept. 22nd");
    assertEquals(9, bibDate.month, msg);
    assertEquals(22, bibDate.day, msg);
    assertEquals(0, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

    bibDate = BibliographicDate.fromUserStr("2024, Dec 31st");
    assertEquals(12, bibDate.month, msg);
    assertEquals(31, bibDate.day, msg);
    assertEquals(2024, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    msg = "Should parse BC, AD, etc.";

    bibDate = BibliographicDate.fromUserStr("300 BC");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(-300, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("300 BC", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("250 B.C.");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(-250, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("250 B.C.", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("26 BCE");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(-26, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("26 BCE", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("Jun 19th, 955 B.C.E.");
    assertEquals(6, bibDate.month, msg);
    assertEquals(19, bibDate.day, msg);
    assertEquals(-955, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("955 B.C.E.", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("300 AD");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(300, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("300 AD", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("955 A.D., Jun 19th");
    assertEquals(6, bibDate.month, msg);
    assertEquals(19, bibDate.day, msg);
    assertEquals(955, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("955 A.D.", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("300 CE");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(300, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("300 CE", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("955 C.E., Jun 19th");
    assertEquals(6, bibDate.month, msg);
    assertEquals(19, bibDate.day, msg);
    assertEquals(955, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("955 C.E.", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

    msg = "Should parse circa prefix abbreviated as c or c.";

    bibDate = BibliographicDate.fromUserStr("c1992 BC");
    assertEquals(0, bibDate.month, msg);
    assertEquals(0, bibDate.day, msg);
    assertEquals(-1992, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("c1992 BC", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("c400 CE");
    assertEquals(400, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("c400 CE", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("c. 1992 BC");
    assertEquals(-1992, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("c. 1992 BC", bibDate.year.rawValue, msg);

    bibDate = BibliographicDate.fromUserStr("circa 1992 BC");  // Worked before the fix; guards the sibling prefixes against regression
    assertEquals(-1992, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("circa 1992 BC", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

  }

//---------------------------------------------------------------------------

  @Test
  void parsedDateStrToBibDateTest()
  {

  //---------------------------------------------------------------------------

    BibliographicDate bibDate = ZoteroDate.parsedDateStrToBibDate("2012-09-18", false);
    String msg = "Should parse year, month, and day";

    assertEquals(18, bibDate.day, msg);
    assertEquals(9, bibDate.month, msg);
    assertEquals(2012, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);
    assertEquals("2012", bibDate.year.rawValue, msg);

  //---------------------------------------------------------------------------

    bibDate = ZoteroDate.parsedDateStrToBibDate("2012-09", false);
    msg = "Should parse year and month without day";

    assertEquals(0, bibDate.day, msg);
    assertEquals(9, bibDate.month, msg);
    assertEquals(2012, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    bibDate = ZoteroDate.parsedDateStrToBibDate("2012", false);
    msg = "Should parse year alone";

    assertEquals(0, bibDate.day, msg);
    assertEquals(0, bibDate.month, msg);
    assertEquals(2012, bibDate.year.numericValueWhereMinusOneEqualsOneBC(), msg);

  //---------------------------------------------------------------------------

    msg = "Should return empty date for missing or out-of-range input";

    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate(null, false), msg);
    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate("", false), msg);
    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate(" ", false), msg);
    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate("2012-13", false), msg);
    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate("2012-09-32", false), msg);

  //---------------------------------------------------------------------------

    // Zotero never produces a signed parsed date. A leading minus sign is rejected, not
    // ignored: ignoring it would make a negative year positive.

    assertEquals(BibliographicDate.EMPTY_DATE, ZoteroDate.parsedDateStrToBibDate("-2012-09-18", false), "Should reject a negative year");

  //---------------------------------------------------------------------------

  }

//---------------------------------------------------------------------------

  @Test
  void bibDateToParsedDateStrTest()
  {
    String msg = "Should give as many parts as the date has";

    assertEquals("2012-09-18", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(18, 9, "2012", false)), msg);
    assertEquals("2012-09", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(0, 9, "2012", false)), msg);
    assertEquals("2012", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(0, 0, "2012", false)), msg);

    assertEquals("2012", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(18, 0, "2012", false)), "Should leave out a day that has no month");
    assertEquals("0044", ZoteroDate.bibDateToParsedDateStr(BibliographicDate.fromYearStr("44", false)), "Should pad the year to four digits");

    BibliographicDate date = new BibliographicDate(18, 9, "2012", false);
    assertEquals(date, ZoteroDate.parsedDateStrToBibDate(ZoteroDate.bibDateToParsedDateStr(date), false), "Should read back as the same date");

    msg = "Should give an empty string for a date with no year or a BC year";

    assertEquals("", ZoteroDate.bibDateToParsedDateStr(BibliographicDate.EMPTY_DATE), msg);
    assertEquals("", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(15, 3, "300 BC", false)), msg);
    assertEquals("", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(15, 3, "1500 BC", false)), msg);

    msg = "Should always give ten characters when asked to, with 00 for missing parts and the year unsigned";

    assertEquals("2012-00-00", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(0, 0, "2012", false), true), msg);
    assertEquals("1500-03-15", ZoteroDate.bibDateToParsedDateStr(new BibliographicDate(15, 3, "1500 BC", false), true), msg);
  }

//---------------------------------------------------------------------------

  @Test
  void numericDateParsesForLocaleKeyedByLanguageAlone()
  {
    // dateFormats.json keys some languages by the language alone ("de", "ar"), with no country part

    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("26.06.2010", "de-DE");
    String msg = "Should parse a German numeric date with the day first";

    assertEquals(26, zoteroDate.getDay(), msg);
    assertEquals(6, zoteroDate.getMonth(), msg);
    assertEquals("2010", zoteroDate.getRawYear(), msg);

    zoteroDate = ZoteroDate.fromUserStr("3/4/2020", "ar-SA");
    msg = "Should parse an Arabic-locale numeric date with the day first";

    assertEquals(3, zoteroDate.getDay(), msg);
    assertEquals(4, zoteroDate.getMonth(), msg);
    assertEquals("2020", zoteroDate.getRawYear(), msg);
  }

//---------------------------------------------------------------------------

  @Test
  void dayMonthOrderFollowsTheLocalesCountry()
  {
    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("3/4/2020", "en-US");
    String msg = "Should read a US numeric date with the month first";

    assertEquals(3, zoteroDate.getMonth(), msg);
    assertEquals(4, zoteroDate.getDay(), msg);

    zoteroDate = ZoteroDate.fromUserStr("3/4/2020", "en-GB");
    msg = "Should read a UK numeric date with the day first";

    assertEquals(4, zoteroDate.getMonth(), msg);
    assertEquals(3, zoteroDate.getDay(), msg);

    // en-AU has no entry of its own in dateFormats.json, so it borrows another English locale's month names

    zoteroDate = ZoteroDate.fromUserStr("3/4/2020", "en-AU");
    msg = "Should read an Australian numeric date with the day first";

    assertEquals(4, zoteroDate.getMonth(), msg);
    assertEquals(3, zoteroDate.getDay(), msg);
  }

//---------------------------------------------------------------------------

  @Test
  void regionalLocaleUsesMonthNamesOfAnotherLocaleWithTheSameLanguage()
  {
    // dateFormats.json has sv-SE but no sv-FI or sv

    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("12 maj 2020", "sv-FI");
    String msg = "Should recognize a Swedish month name for Swedish as used in Finland";

    assertEquals(5, zoteroDate.getMonth(), msg);
    assertEquals(12, zoteroDate.getDay(), msg);
  }

//---------------------------------------------------------------------------

  @Test
  void daySuffixesFollowTheCurrentLocale()
  {
    // Each locale has its own day suffixes; a day pattern kept from an earlier locale would miss one of these days

    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("June 1er 2020", "fr-FR");
    assertEquals(1, zoteroDate.getDay(), "Should parse a French day suffix");

    zoteroDate = ZoteroDate.fromUserStr("June 1st 2020", "en-US");
    assertEquals(1, zoteroDate.getDay(), "Should parse an English day suffix after a French date");
  }

//---------------------------------------------------------------------------

  @Test
  void monthNamesWithRegexCharactersMatchLiterally()
  {
    // Hungarian short month names end in a period, and Japanese ones are in parentheses

    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("január 5, 2020", "hu-HU");
    String msg = "Should recognize a full Hungarian month name";

    assertEquals(1, zoteroDate.getMonth(), msg);
    assertEquals(5, zoteroDate.getDay(), msg);

    zoteroDate = ZoteroDate.fromUserStr("Jan. 5, 2020", "hu-HU");
    msg = "Should recognize an abbreviated Hungarian month name";

    assertEquals(1, zoteroDate.getMonth(), msg);
    assertEquals(5, zoteroDate.getDay(), msg);

    zoteroDate = ZoteroDate.fromUserStr("4月 26日 2020", "ja-JP");
    msg = "Should keep the day that follows a Japanese month";

    assertEquals(4, zoteroDate.getMonth(), msg);
    assertEquals(26, zoteroDate.getDay(), msg);
    assertEquals("2020", zoteroDate.getRawYear(), msg);

    zoteroDate = ZoteroDate.fromUserStr("1月 26日 2020", "ja-JP");
    msg = "Should keep the day that follows the first Japanese month";

    assertEquals(1, zoteroDate.getMonth(), msg);
    assertEquals(26, zoteroDate.getDay(), msg);
  }

//---------------------------------------------------------------------------

  @Test
  void greekMonthNamesMapToTheirMonths()
  {
    ZoteroDate zoteroDate = ZoteroDate.fromUserStr("5 Ιουνίου 2020", "el-GR");
    String msg = "Should read June in a full Greek date";

    assertEquals(6, zoteroDate.getMonth(), msg);
    assertEquals(5, zoteroDate.getDay(), msg);

    zoteroDate = ZoteroDate.fromUserStr("15 Μαΐου 2020", "el-GR");
    msg = "Should read May in a full Greek date";

    assertEquals(5, zoteroDate.getMonth(), msg);
    assertEquals(15, zoteroDate.getDay(), msg);

    assertEquals(5, ZoteroDate.fromUserStr("Μάιος 2020", "el-GR").getMonth(), "Should read the Greek name of May on its own");
    assertEquals(12, ZoteroDate.fromUserStr("Δεκ 2020", "el-GR").getMonth(), "Should read the Greek abbreviation of December");
    assertEquals(10, ZoteroDate.fromUserStr("October 2020", "el-GR").getMonth(), "Should read an English month name under a Greek locale");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

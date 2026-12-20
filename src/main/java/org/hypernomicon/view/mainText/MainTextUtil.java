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

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.previewWindow.PreviewWindow.PreviewSource.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.MediaUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.Util.*;

import java.io.IOException;
import java.lang.reflect.Constructor;
import java.nio.charset.StandardCharsets;
import java.util.*;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import static org.apache.commons.text.StringEscapeUtils.*;

import org.apache.commons.lang3.mutable.MutableBoolean;
import org.apache.commons.lang3.mutable.MutableInt;

import org.hypernomicon.dialogs.MultiLinkActionDlgCtrlr;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.searchKeys.*;
import org.hypernomicon.model.unities.*;
import org.hypernomicon.previewWindow.PreviewWindow;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.view.HyperView.TextViewInfo;
import org.hypernomicon.view.mainText.HtmlTextNodeList.HtmlTextNode;

import org.jsoup.Jsoup;
import org.jsoup.nodes.*;
import org.jsoup.parser.Parser;

import com.google.common.collect.Ordering;

import javafx.collections.ListChangeListener;
import javafx.event.EventHandler;
import javafx.scene.*;
import javafx.scene.Node;
import javafx.scene.control.ContextMenu;
import javafx.scene.control.MenuItem;
import javafx.scene.input.*;
import javafx.scene.layout.VBox;
import javafx.scene.web.WebEngine;
import javafx.scene.web.WebView;
import javafx.stage.Modality;
import javafx.stage.Window;

import netscape.javascript.JSException;
import netscape.javascript.JSObject;

//---------------------------------------------------------------------------

public final class MainTextUtil
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private MainTextUtil() { throw new UnsupportedOperationException("Instantiation of utility class is not allowed."); }

  public static String        headContent,
                              scriptContent;

  private static String       editingScriptContent,
                              hiliteStyles,
                              editingStyles,
                              editingHeadContent;

  /** Marks the style element {@link #prepHtmlForEditing} adds, so {@link #getHtmlFromEditor} can remove exactly it. */
  private static final String EDITING_STYLES_ID = "hnEditingStyles";

  private static final Pattern HEAD_TAG = Pattern.compile("<head[^>]*>", Pattern.CASE_INSENSITIVE);

  /* *********************************************************** */
  /*                                                             */
  /*   Some of these constants are duplicated in mainText.js     */
  /*                                                             */
  /* *********************************************************** */

  public static final String  EMBEDDED_FILE_TAG = "misc-file",

                              /**
                               * EMPTY_FONT_CSS is needed because before JavaFX 24, font-family: "" had no effect. Starting
                               * with JavaFX 24, it sets the font to Times New Roman. Setting it to inherit reverts to the
                               * previous behavior.
                               */
                              EMPTY_FONT_CSS = """
                                span[style*='font-family: ""'],
                                span[style*='font-family: &quot;&quot;'] { font-family: inherit !important; }
                                """;

  static final String         NO_LINKS_ATTR              = "hypncon-no-links",
                              ALPHA_SORTED_OUTER_CLASS   = "sortedKeyWorksAZ",
                              NUMERIC_SORTED_OUTER_CLASS = "sortedKeyWorks19";
  private static final String ALPHA_SORTED_INNER_CLASS   = "keyWorksSpanAZ",
                              NUMERIC_SORTED_INNER_CLASS = "keyWorksSpan19",
                              TOPMOST_CLASS              = "topmostKeyWorksSpan";

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final int JS_EVENT_OPEN_RECORD         = 1,
                           JS_EVENT_OPEN_PREVIEW        = 2,
                           JS_EVENT_OPEN_URL            = 3,
                           JS_EVENT_LAUNCH_FILE         = 4,
                           JS_EVENT_OPEN_FILE           = 5,    // May launch or open preview depending on user setting
                           JS_EVENT_SET_SORT_KEY_METHOD = 6;
  static final int         JS_EVENT_DETAILED_KEY_WORKS  = 7;
  private static final int JS_EVENT_OPEN_CHOOSER        = 8;

  static void init() throws IOException
  {
    StringBuilder sb = new StringBuilder();

    readResourceTextFile("resources/mainText.js", sb);

    scriptContent = "<script>" + sb + "</script>";

    readResourceTextFile("resources/mainTextEdit.js", sb);

    editingScriptContent = "<script>" + sb + "</script>";

    hiliteStyles = ".hypernomiconHilite { background-color: yellow; } .hypernomiconHilite.hypernomiconHiliteCurrent { background-color: orange; }";

    editingStyles = "a { pointer-events: none; } " + hiliteStyles;

    editingHeadContent = editingScriptContent + "<style id=\"" + EDITING_STYLES_ID + "\">" + editingStyles + "</style>";

    headContent = scriptContent +

      "<style type=\"text/css\">\n" +
      "  " + hiliteStyles + '\n' +
      "  details summary { outline: none; }\n" +
      "  a:link {color:#0000FF; } a:visited {color:#0000FF; }\n" +
      "</style></head>";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static double lastEventID = -1;

  public static void handleJSEvent(String htmlToUse, WebEngine weToUse)
  {
    handleJSEvent(htmlToUse, weToUse, null);
  }

  @SuppressWarnings("removal")
  static void handleJSEvent(String htmlToUse, WebEngine weToUse, TextViewInfo textViewInfo)
  {
    HDT_Record record = null;
    JSObject jsToJava;

    // It might seem strange to do this instead of passing an object to javascript with methods the script can call
    // but for some reason WebEngine.setMember doesn't seem to work while the mentions index thread is running.

    try { jsToJava = (JSObject) weToUse.executeScript("jsToJava"); } catch (JSException e) { return; }

    Object obj = jsToJava.getMember("eventType");
    if ((obj instanceof Integer) == false) return;

    int jsEvent = (Integer)obj;
    double jsEventID = (Double)jsToJava.getMember("eventID");

    if (jsEventID == lastEventID) return;

    lastEventID = jsEventID;

    // While a modal dialog is open, the only view that can be clicked is one inside that dialog. Navigating
    // the main window or opening another window underneath it is not safe in the middle of whatever
    // operation the dialog is part of, so only external links are followed.

    if ((jsEvent != JS_EVENT_OPEN_URL) && (ui.windows.getOutermostModality() != Modality.NONE))
      return;

    if (jsEvent == JS_EVENT_OPEN_FILE)
      jsEvent = ui.btnPointerLaunch.isSelected() ? JS_EVENT_LAUNCH_FILE : JS_EVENT_OPEN_PREVIEW;

    if ((jsEvent == JS_EVENT_OPEN_RECORD) || (jsEvent == JS_EVENT_LAUNCH_FILE) || (jsEvent == JS_EVENT_OPEN_PREVIEW))
    {
      int recordID      = (Integer) jsToJava.getMember("recordID"),
          recordTypeOrd = (Integer) jsToJava.getMember("recordType");

      record = db.records(getEnumVal(recordTypeOrd, RecordType.class)).getByID(recordID);

      if ((record instanceof HDT_RecordWithFolderPath) && (jsEvent == JS_EVENT_OPEN_PREVIEW))
        jsEvent = JS_EVENT_LAUNCH_FILE;
    }

    switch (jsEvent)
    {
      case JS_EVENT_OPEN_RECORD :

        openRecordLinkAction(record);
        break;

      case JS_EVENT_OPEN_PREVIEW :

        previewRecordLinkAction(record);
        break;

      case JS_EVENT_OPEN_URL :

        openWebLink((String) jsToJava.getMember("url"));
        break;

      case JS_EVENT_LAUNCH_FILE :

        launchRecordLinkAction(record);
        break;

      case JS_EVENT_OPEN_CHOOSER :

        Object recsObj = jsToJava.getMember("records");

        if (recsObj instanceof JSObject jsArray)
          showChooserPopup(jsArray, (String) jsToJava.getMember("searchKeyText"));

        break;

      case JS_EVENT_SET_SORT_KEY_METHOD :

        db.prefs.putBoolean(PrefKey.KEY_WORK_SORT_BY_NAME, (Boolean)jsToJava.getMember("sortByName"));
        break;

      case JS_EVENT_DETAILED_KEY_WORKS :

        textViewInfo.detailedWorks = (textViewInfo.detailedWorks == false);

        Document doc = Jsoup.parse(htmlToUse);

        toggleDetailedKeyWorks(doc, NUMERIC_SORTED_INNER_CLASS, false, weToUse, textViewInfo.detailedWorks);
        toggleDetailedKeyWorks(doc, ALPHA_SORTED_INNER_CLASS, true, weToUse, textViewInfo.detailedWorks);

        break;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void previewRecordLinkAction(HDT_Record target)
  {
    if (target instanceof HDT_RecordWithFilePath recordWithFilePath)
      PreviewWindow.show(pvsOther, recordWithFilePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void launchRecordLinkAction(HDT_Record target)
  {
    switch (target.getType())
    {
      case hdtMiscFile : case hdtNote :

        HDT_RecordWithPath recordWithPath = (HDT_RecordWithPath) target;

        if (recordWithPath.pathNotEmpty())
          launchFile(recordWithPath.filePath());

        break;

      case hdtWork :

        ((HDT_Work) target).launch(-1);
        break;

      default : break;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void openRecordLinkAction(HDT_Record target)
  {
    if (target.getType() == hdtWorkLabel)
      ui.goToTreeRecord(target);
    else
      ui.goToRecord(target, true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("removal")
  private static void showChooserPopup(JSObject jsArray, String searchKeyText)
  {
    List<HDT_Record> records = new ArrayList<>();

    int len = (Integer) jsArray.getMember("length");

    for (int ndx = 0; ndx < len; ndx++)
    {
      JSObject pair   = (JSObject) jsArray.getSlot(ndx);

      int typeOrd     = (Integer) pair.getSlot(0),
          id          = (Integer) pair.getSlot(1);

      RecordType type = getEnumVal(typeOrd, RecordType.class);

      records.add(db.records(type).getByID(id));
    }

    new MultiLinkActionDlgCtrlr(records, searchKeyText).showModal();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static Document makeDocLinksExternal(Document doc)
  {
    doc.getElementsByTag("a").forEach(link ->
    {
      if (link.hasAttr("hypncon")) return;

      String url = link.hasAttr("href") ? link.attr("href") : "javascript:void(0);";
      link.attributes().put(new Attribute("onclick", "openURL('" + escapeEcmaScript(url) + "'); return false;"));
    });

    return doc;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private enum LinkKind { none, web, keyword }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void addLinks(HtmlTextNodeList nodes, Set<HDT_Record> recordsToHilite)
  {
    String entirePlainText = nodes.toString();
    Iterator<KeywordLink> keywordLinkIterator = KeywordLinkScanner.scan(entirePlainText).iterator();

    KeywordLink keywordLink = keywordLinkIterator.hasNext() ? keywordLinkIterator.next() : null;

    for (int curMatchNdx = 0; curMatchNdx < entirePlainText.length();)
    {
      LinkKind kind = LinkKind.none;

      if ("http".equalsIgnoreCase(safeSubstring(entirePlainText, curMatchNdx, curMatchNdx + 4)))
        kind = LinkKind.web;
      else if ((keywordLink != null) && (curMatchNdx == keywordLink.getOffset()))
        kind = LinkKind.keyword;

      if (kind != LinkKind.none) // Got a match
      {
        int linkTextLen = kind == LinkKind.web ? getWebLinkLen(curMatchNdx, entirePlainText) : keywordLink.getLength();

        for (HtmlTextNode node : nodes.getLinkNodes(curMatchNdx, curMatchNdx + linkTextLen)) // 1. Get list of node objects corresponding to matching text
        {
          TextNode textNode = node.getTextNode(); // 2. For each node object in list:

          if (curMatchNdx > node.getStartNdx()) // 3. split the textnode if match start ndx does not match start ndx of text in textnode
            textNode = node.updateStartNdx(curMatchNdx, true);

          String displayText = safeSubstring(node.getText(), 0, linkTextLen);

          if (kind == LinkKind.web)
          {
            textNode.before("<a href=\"\" onclick=\"openURL('" + escapeEcmaScript(htmlEscaper.escape(displayText)) + "'); return false;\">" + htmlEscaper.escape(displayText) + "</a>"); // 4. Insert anchor
          }
          else
          {
            String klass = (recordsToHilite != null) && keywordLink.recordStream().anyMatch(recordsToHilite::contains) ? "hypernomiconHilite" : "";

            textNode.before(getKeywordLink(displayText, keywordLink, "", klass));  // 4. Insert anchor
          }

          int offset = displayText.length();
          node.updateStartNdx(curMatchNdx + offset, false);
          textNode.text(node.getText()); // 5. Remove link text from text node

          curMatchNdx += offset; // 6. Update oldNdx
          linkTextLen -= offset; // 7. Reduce amount of text that still needs to be turned into a link
        }

        if (kind == LinkKind.keyword)
          keywordLink = keywordLinkIterator.hasNext() ? keywordLinkIterator.next() : null;
      }
      else // there was no link this time
      {
        curMatchNdx++;
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static int getWebLinkLen(int startNdx, CharSequence text)
  {
    int ndx = startNdx;

    while ((ndx < text.length()) && charIsPartOfWebLink(text, ndx)) ndx++;

    return ndx - startNdx;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String getKeywordLink(String html, KeywordLink link)
  {
    return getKeywordLink(html, link, "", "");
  }

  static String getKeywordLink(String html, KeywordLink link, String style)
  {
    return getKeywordLink(html, link, style, "");
  }

  private static String getKeywordLink(String html, KeywordLink link, String style, String klass)
  {
    if (strNotNullOrEmpty(style)) style = " style=\"" + style + '"';

    if (strNotNullOrEmpty(klass)) klass = " class=\"" + klass + '"';

    if (link.isSingle())
    {
      HDT_Record record = link.getRecord();

      if (record.getType() == hdtMiscFile)
        return getGoToRecordAnchor(record, style + klass, html) + "&nbsp;" +
          "<a hypncon=\"true\" href=\"\" title=\"Jump to this record\" onclick=\"javascript:openRecord(" + getOpenRecordParms(record) + "); return false;\">" + "<img border=0 width=16 height=16 src=\"" + imgDataURI("resources/images/view-form.png") + "\"></img></a>";

      return getGoToRecordAnchor(record, style + klass, html);
    }

    // Collect record IDs/types into a JS array string

    StringBuilder paramSB = new StringBuilder("["),
                  tooltipSB = new StringBuilder();

    link.recordStream().forEach(record ->
    {
      if (paramSB.length() > 1) paramSB.append(',');
      paramSB.append('[').append(record.getType().ordinal()).append(',').append(record.getID()).append(']');

      if (tooltipSB.length() > 1) tooltipSB.append('\n');
      tooltipSB.append(recordTooltip(record));
    });

    paramSB.append(']');

    String searchKeyText = link.getAllBindings().iterator().next().getUserText(),
           handler = "javascript:openChooser(" + paramSB + ",'" + escapeEcmaScript(htmlEscaper.escape(searchKeyText)) + "'); return false;";

    return "<a href=\"\""
       +   " title=\"" + tooltipSB + '"'
       +   " onclick=\"" + handler + '"'
       +   " oncontextmenu=\"" + handler + '"'
       +   style + klass + " hypncon=\"true\">"
       +   html
       +   "</a>";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String getOpenRecordParms(HDT_Record record)
  {
    return record.getType().ordinal() + "," + record.getID();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static String getGoToRecordAnchor(HDT_Record record, String extraAttribs, String content)
  {
    String parms = getOpenRecordParms(record),
           anchor = "<a title=\"" + recordTooltip(record) + '"' + extraAttribs + " hypncon=\"true\" ";

    return anchor + switch (record.getType())
    {
      case hdtMiscFile ->
        "href=\"\" onclick=\"javascript:openFile(" + parms + "); return false;\">" + content + "</a>";

      case hdtWork, hdtNote ->
        "oncontextmenu=\"openFile(" + parms + "); return false;\" href=\"\" onclick=\"javascript:openRecord(" + parms + "); return false;\">" + content + "</a>";

      default ->
        "href=\"\" onclick=\"javascript:openRecord(" + parms + "); return false;\">" + content + "</a>";
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String recordTooltip(HDT_Record record)
  {
    String typeName = getTypeName(record.getType());

    switch (record.getType())
    {
      case hdtWork :

        HDT_Work work = (HDT_Work) record;

        if (work.workType.isNotNull())
          typeName = work.workType.get().name();

        break;

      case hdtMiscFile :

        HDT_MiscFile miscFile = (HDT_MiscFile) record;

        if (miscFile.fileType.isNotNull())
          typeName = typeName + " - " + miscFile.fileType.get().name();

        if (miscFile.pathNotEmpty())
          return htmlEscaper.escape('(' + typeName + ") " + miscFile.getPath().getNameStr());

        break;

      default : break;
    }

    return htmlEscaper.escape('(' + typeName + ") " + record.defaultChoiceText());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void toggleDetailedKeyWorks(Document doc, String className, boolean sortByName, WebEngine weToUse, boolean detailed)
  {
    doc.getElementsByClass(className).forEach(span ->
    {
      int recordID = parseInt(span.attr("hypnconID"), -1),
          recordTypeOrd = parseInt(span.attr("hypnconType"), -1);
      RecordType recordType = getEnumVal(recordTypeOrd, RecordType.class);

      HDT_RecordWithMainText record = (HDT_RecordWithMainText) db.records(recordType).getByID(recordID);

      StringBuilder innerHtml = new StringBuilder();

      if (detailed)
        appendDetailedKeyWorkBody(record.keyWorksUnmod(), innerHtml, sortByName, span.hasClass(TOPMOST_CLASS));
      else
        appendKeyWorkBody(record.keyWorksUnmod(), innerHtml, sortByName);

      weToUse.executeScript("document.getElementById(\"" + span.id() + "\").innerHTML = \"" + escapeEcmaScript(innerHtml.toString()) + "\";");
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void appendKeyWorkSpanAndBody(HDT_RecordWithMainText recordWMT, StringBuilder innerHtml, boolean sortByName, MutableInt tagNdx, boolean topmost, TextViewInfo textViewInfo)
  {
    innerHtml.append(keyWorkSpanElement(recordWMT, tagNdx, sortByName, topmost));

    List<KeyWork> keyWorks = recordWMT.keyWorksUnmod();

    if (textViewInfo.detailedWorks)
      appendDetailedKeyWorkBody(keyWorks, innerHtml, sortByName, topmost);
    else
      appendKeyWorkBody(keyWorks, innerHtml, sortByName);

    innerHtml.append("</span>");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void appendKeyWorkBody(List<KeyWork> keyWorks, StringBuilder innerHtml, boolean sortByName)
  {
    innerHtml.append(keyWorks.stream()
      .sorted(sortByName ? Comparator.comparing(kw -> kw.getSearchKey(true), String::compareToIgnoreCase) : Comparator.naturalOrder())
      .map(keyWork ->
    {
      String searchKeyHtml = htmlEscaper.escape(keyWork.getSearchKey(true)).replace(" ", "&nbsp;");
      return getKeywordLink(searchKeyHtml, new KeywordLink(0, searchKeyHtml.length(), new KeywordBinding(searchKeyHtml, keyWork.getRecord())));

    }).collect(Collectors.joining(", ")));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Returns HTML for record description that is being embedded within another record's description

  static String getSecondaryDisplayHtml(HDT_RecordWithMainText recordWMT, MutableInt tagNdx, TextViewInfo textViewInfo)
  {
    MainText mainText = recordWMT.getMainText();
    List<KeyWork> keyWorks = recordWMT.keyWorksUnmod();
    Document doc = jsoupParse(prepHtmlForDisplay(mainText.getHtml()));
    String embeddedHtml = doc.body().html();

    if (collEmpty(keyWorks))
      return embeddedHtml;

    boolean sortByName = db.prefs.getBoolean(PrefKey.KEY_WORK_SORT_BY_NAME, true);

    StringBuilder secondaryHtml = new StringBuilder("<div class=\"").append(NUMERIC_SORTED_OUTER_CLASS).append("\" style=\"display: ").append(sortByName ? "none" : "block").append(";\"><b>Key Works:&nbsp;</b>");
    appendKeyWorkSpanAndBody(recordWMT, secondaryHtml, false, tagNdx, false, textViewInfo);

    secondaryHtml.append("</div><div class=\"").append(ALPHA_SORTED_OUTER_CLASS).append("\" style=\"display: ").append(sortByName ? "block" : "none").append(";\"><b>Key Works:&nbsp;</b>");
    appendKeyWorkSpanAndBody(recordWMT, secondaryHtml, true, tagNdx, false, textViewInfo);

    secondaryHtml.append("</div>");

    if (strNotNullOrEmpty(convertToSingleLine(mainText.getPlain()).strip()) || mainText.getHtml().contains("&lt;" + EMBEDDED_FILE_TAG + ' '))
      secondaryHtml.append("<br>").append(embeddedHtml);

    return secondaryHtml.toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void appendDetailedKeyWorkBody(List<KeyWork> keyWorks, StringBuilder innerHtml, boolean sortByName, boolean topmost)
  {
    List<KeyWork> sortedKeys = new ArrayList<>(keyWorks);
    MutableBoolean firstOne = new MutableBoolean(true);

    if (sortByName)
      sortedKeys.sort(Comparator.comparing(keyWork -> keyWork.getRecord().getShortAuthorsStr(true)));
    else
      sortedKeys.sort(null);

    sortedKeys.forEach(key ->
    {
      if (firstOne.isFalse() || (topmost == false))
        innerHtml.append("<br>");

      firstOne.setFalse();

      innerHtml.append("<a hypncon=\"true\" href=\"\" title=\"Show in Preview Window\" onclick=\"javascript:openPreview(").append(getOpenRecordParms(key.getRecord())).append("); return false;\">")
               .append("<img border=0 width=16 height=16 src=\"").append(imgDataURIbyRecord(key.getRecord())).append("\"></img></a>");

      String authorBibStr;

      switch (key.getRecord().getType())
      {
        case hdtWork :

          HDT_Work work = (HDT_Work) key.getRecord();

          authorBibStr = work.getShortAuthorsStr(true);
          if (strNotNullOrEmpty(authorBibStr))
            innerHtml.append("&nbsp;<span ").append(NO_LINKS_ATTR).append("=true>").append(htmlEscaper.escape(authorBibStr)).append("</span>");

          if (strNotNullOrEmpty(work.getYearStr()))
            innerHtml.append("&nbsp;(").append(htmlEscaper.escape(work.getYearStr())).append(')');

          innerHtml.append("&nbsp;").append(getGoToRecordAnchor(work, "", htmlEscaper.escape(work.name())));

          break;

        case hdtMiscFile :

          HDT_MiscFile miscFile = (HDT_MiscFile) key.getRecord();

          authorBibStr = miscFile.getShortAuthorsStr(true);
          if (strNotNullOrEmpty(authorBibStr))
            innerHtml.append("&nbsp;<span ").append(NO_LINKS_ATTR).append("=true>").append(htmlEscaper.escape(authorBibStr)).append("</span>");

          innerHtml.append("&nbsp;").append(getGoToRecordAnchor(miscFile, "", htmlEscaper.escape(miscFile.name()))).append("&nbsp;")
                   .append("<a hypncon=\"true\" href=\"\" title=\"Jump to this record\" onclick=\"javascript:openRecord(").append(getOpenRecordParms(miscFile)).append("); return false;\">").append("<img border=0 width=16 height=16 src=\"").append(imgDataURI("resources/images/view-form.png")).append("\"></img></a>");

          break;

        default :

          break;
      }
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static int webEngineScrollPos(WebEngine theWE)
  {
    return (Integer) theWE.executeScript("document.body.scrollTop");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void appendImgTagsForLabel(HDT_WorkLabel label, StringBuilder innerHtml, boolean addSpace)
  {
    innerHtml.append("<span style=\"display:inline-block; font-size:12pt; width:16px; height:16px; padding:0px; border:0px; margin:0px;\">")
             .append(getGoToRecordAnchor(label, " style=\"width:16px; height:16px; padding:0px; border:0px; margin:0px; background-repeat: no-repeat; background-image:url('" + imgDataURIbyRecord(label) + "'); text-decoration: none;\"",
                                         "&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;"))
             .append("</span>");

    if (addSpace) innerHtml.append("&nbsp;"); // Seems to be an inconsistency in how img tags (and spans with images)
                                              // are handled by the rendering engine; in a <summary> tag, there is no space after images

    nullSwitch(label.getHub(), hub -> hub.getSpokes().forEachOrdered(spoke ->
    {
      if (spoke.getType() == hdtWorkLabel) return;

      innerHtml.append("<span style=\"display:inline-block; font-size:12pt; width:16px; height:16px; padding:0px; border:0px; margin:0px;\">")
               .append(getGoToRecordAnchor(spoke, " style=\"width:16px; height:16px; padding:0px; border:0px; margin:0px; background-repeat: no-repeat;background-image:url('" + imgDataURIbyRecord(spoke) + "'); text-decoration: none;\"",
                                           "&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;&nbsp;"))
               .append("</span>");

      if (addSpace) innerHtml.append("&nbsp;"); // Seems to be an inconsistency in how img tags (and spans with images)
    }));                                        // are handled by the rendering engine; in a <summary> tag, there is no space after images
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String getAnchorForUnitable(HDT_RecordWithMainText uRecord)
  {
    uRecord = uRecord.mainSpoke();

    String recordName = htmlEscaper.escape(uRecord.getType() == hdtConcept ? ((HDT_Concept) uRecord).extendedName(true) : uRecord.name());

    return getKeywordLink(recordName, new KeywordLink(0, uRecord.name().length(), new KeywordBinding(uRecord.name(), uRecord)), "text-decoration: none;");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String keyWorkSpanElement(HDT_RecordWithMainText recordWMT, MutableInt tagNdx, boolean sortByName, boolean topmost)
  {
    tagNdx.increment();

    String span = "<span id=SKW" + tagNdx + " hypnconType=" + recordWMT.getType().ordinal() + " hypnconID=" + recordWMT.getID();

    return span + " class=\"" + (sortByName ? ALPHA_SORTED_INNER_CLASS : NUMERIC_SORTED_INNER_CLASS) + (topmost ? ' ' + TOPMOST_CLASS : "") + "\">";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static String detailsTag(String divitID, TextViewInfo textViewInfo, boolean defOpen)
  {
    boolean open = false;

    String strippedDivitID = divitID;

    if (divitID.startsWith("alp") || divitID.startsWith("num"))
      strippedDivitID = divitID.substring(3);

    if (textViewInfo.openDivits == null)
      open = defOpen;
    else if (textViewInfo.openDivits.contains(strippedDivitID))
      open = true;

    if (open)
    {
      if (textViewInfo.openDivits == null)
        textViewInfo.openDivits = new HashSet<>();

      textViewInfo.openDivits.add(strippedDivitID);
    }

    return "<details id=\"" + divitID + "\" " + (open ? "open" : "closed") + '>';
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static void appendSubLabelsKeyWorkBody(HDT_WorkLabel parentLabel, StringBuilder innerHtml, boolean sortByName, MutableInt tagNdx, TextViewInfo textViewInfo, String parentDivitID)
  {
    if ((parentLabel == null) || parentLabel.subLabels.isEmpty()) return;

    Ordering.from(Comparator.comparing(HDT_Record::name)).immutableSortedCopy(parentLabel.subLabels).forEach(label ->
    {
      if (label.subLabels.isEmpty() == false)
      {
        String divitID = parentDivitID + makeElementID(label);

        innerHtml.append("<br>").append(detailsTag(divitID, textViewInfo, false)).append("<summary>");

        appendImgTagsForLabel(label, innerHtml, true);

        innerHtml.append("<b>").append(getAnchorForUnitable(label)).append(":</b>&nbsp;");

        appendKeyWorkSpanAndBody(label, innerHtml, sortByName, tagNdx, false, textViewInfo);

        innerHtml.append("</summary><div style=\"margin-left: 3.5em;\">");

        appendSubLabelsKeyWorkBody(label, innerHtml, sortByName, tagNdx, textViewInfo, divitID);

        innerHtml.append("</div></details>");
      }
      else
      {
        innerHtml.append("<br>");

        appendImgTagsForLabel(label, innerHtml, false);

        innerHtml.append("<b>").append(getAnchorForUnitable(label)).append(":</b>&nbsp;");

        appendKeyWorkSpanAndBody(label, innerHtml, sortByName, tagNdx, false, textViewInfo);

        innerHtml.append("<br>");
      }
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The HTML for a description stored as plain text. The text is escaped, so that text in angle brackets,
   * such as an email address, shows as typed instead of being read as a tag; the editor would save such
   * a tag as an element, and its text would no longer show.
   */
  private static String convertPlainMainTextToHtml(String input)
  {
    String bodyHtml;

    if (input.isEmpty())
      bodyHtml = "<br>";
    else
    {
      bodyHtml = trimLines(htmlEscaper.escape(input)).replace("\t", "<span class=\"Apple-tab-span\" style=\"white-space:pre\"> </span>");

      while (bodyHtml.contains("\n\n"))
        bodyHtml = bodyHtml.replace("\n\n", "\n<br>\n");

      bodyHtml = bodyHtml.replace("\n", "</p><p>");
    }

    return "<html dir=\"ltr\"><head>" +
           styleTag() +
           "</head><body contenteditable=\"true\"><p>" +
           bodyHtml +
           "</p></body></html>";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static final String MARGIN_STYLE = "margin-right: 20px;";

  static String styleTag()
  {
    return "<style>p { margin-top: 0em; margin-bottom: 0em; } " +
           "body { " + MARGIN_STYLE +
           " font-family: \"" + getDBStylePref(PrefKey.DEF_DESC_FONT_FAMILY, "arial") + "\";" +
           " font-size: " + getDBStylePref(PrefKey.DEF_DESC_FONT_SIZE, "10pt") + "; } </style>";
  }

  private static String getDBStylePref(String key, String def)
  {
    return db.prefs == null ? def : db.prefs.get(key, def);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * An embedded misc-file tag found in a record's main text HTML.
   * @param startNdx Starting position of the tag in the HTML string
   * @param endNdx Ending position (exclusive) of the tag in the HTML string
   * @param element The parsed misc-file element (from jsoup)
   * @param miscFile The referenced MiscFile record, or null if the tag references a non-existing record (orphaned)
   */
  public record EmbeddedFileTag(int startNdx, int endNdx, Element element, HDT_MiscFile miscFile) {}

  /**
   * Finds all embedded misc-file tags in a record's main text HTML.
   * Tags with invalid IDs or malformed markup are silently skipped.
   * @param str The HTML of the record's main text
   * @return List of embedded file tags found, in document order
   */
  public static List<EmbeddedFileTag> findEmbeddedFileTags(String str)
  {
    List<EmbeddedFileTag> tags = new ArrayList<>();
    String searchToken = "&lt;" + EMBEDDED_FILE_TAG;
    int startNdx = str.indexOf(searchToken);

    while (startNdx >= 0)
    {
      int endNdx = str.indexOf("&gt;", startNdx);

      if (endNdx >= 0)
      {
        endNdx += 4;
        String tagText = Parser.unescapeEntities(str.substring(startNdx, endNdx), true);

        Element element = jsoupParse(tagText).getElementsByTag(EMBEDDED_FILE_TAG).first();

        int miscFileID = nullSwitch(element, -1, el -> parseInt(el.attr("id"), -1));

        if (miscFileID >= 1)
          tags.add(new EmbeddedFileTag(startNdx, endNdx, element, db.miscFiles.getByID(miscFileID)));
      }

      startNdx = str.indexOf(searchToken, startNdx + 1);
    }

    return tags;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String extractTextFromHTML(String html)
  {
    return extractTextFromHTML(html, false);
  }

  public static String extractTextFromHTML(String html, boolean forComparison)
  {
    return jsoupParse(prepHtmlForDisplay(html, forComparison)).text().strip();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String prepHtmlForDisplay(String str)
  {
    return prepHtmlForDisplay(str, false);
  }

  private static String prepHtmlForDisplay(String str, boolean forEditor)
  {
    if (str.contains("</html>") == false)
      return convertPlainMainTextToHtml(str);

    if (forEditor)
      return str;

    List<EmbeddedFileTag> tags = findEmbeddedFileTags(str);

    if (tags.isEmpty() == false)
    {
      StringBuilder result = new StringBuilder();
      int lastEnd = 0;

      for (EmbeddedFileTag tag : tags)
      {
        result.append(str, lastEnd, tag.startNdx());

        if (tag.miscFile() != null)
        {
          String heightAttr = tag.element().attr("height"),
                 widthAttr  = tag.element().attr("width");

          if (heightAttr.isBlank() == false)
            heightAttr = " height=\"" + heightAttr + '"';

          if (widthAttr.isBlank() == false)
            widthAttr = " width=\"" + widthAttr + '"';

          String url = nullSwitch(tag.miscFile().filePath(), "", FilePath::toURLString);

          result.append("<img src=\"").append(url).append("\" alt=\"\"").append(heightAttr).append(widthAttr).append("/><br>")
                .append("<a hypncon=\"true\" href=\"\" title=\"Go to this misc. file record\" onclick=\"javascript:openRecord(")
                .append(getOpenRecordParms(tag.miscFile())).append("); return false;\">").append(tag.miscFile().name()).append("</a>");
        }
        else
        {
          result.append(str, tag.startNdx(), tag.endNdx());
        }

        lastEnd = tag.endNdx();
      }

      result.append(str, lastEnd, str.length());
      str = result.toString();
    }

    return str;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The HTML the editor loads: the stored document (or the one built for plain
   * text) with the editing script and styles inserted at the start of its head,
   * as elements of their own. They used to be spliced into the document's own
   * bare {@code <style>} tag, so a stored document without one (a head built
   * with a typed style tag, or pasted whole) was edited without the script, and
   * the first link-aware action threw a ReferenceError on the FX thread.
   */
  public static String prepHtmlForEditing(String hyperText)
  {
    hyperText = prepHtmlForDisplay(hyperText, true);

    Matcher matcher = HEAD_TAG.matcher(hyperText);

    if (matcher.find())
      return hyperText.substring(0, matcher.end()) + editingHeadContent + hyperText.substring(matcher.end());

    return editingHeadContent + hyperText;  // No head element; the parser puts head content that precedes the body into the implied head
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String getHtmlFromEditor(String editorHtml)
  {
    Document doc = jsoupParse(editorHtml);

    doc.getElementsByTag("script").forEach(Element::remove);
    doc.getElementsByAttributeValue("id", "key_works").forEach(Element::remove);
    doc.getElementsByAttributeValue("id", EDITING_STYLES_ID).forEach(Element::remove);

    return doc.html();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final List<Integer> zoomFactors = List.of(25, 33, 50, 67, 75, 80, 90, 100, 110, 125, 150, 175, 200, 250, 300, 400, 500);

  public static void webViewAddZoom(WebView view, String prefID)
  {
    view.addEventFilter(ScrollEvent.SCROLL, event ->
    {
      double deltaY = event.getDeltaY();
      if ((event.isControlDown() == false) || (deltaY == 0)) return;

      event.consume();

      doWebViewZoom(view, prefID, deltaY > 0 ? 1 : -1);
    });

    view.addEventFilter(KeyEvent.KEY_PRESSED, event ->
    {
      if (event.isShortcutDown())
      {
        if ((event.getCode() == KeyCode.PLUS    ) ||
            (event.getCode() == KeyCode.EQUALS  ) ||
            (event.getCode() == KeyCode.MINUS   ) ||
            (event.getCode() == KeyCode.SUBTRACT) ||
            (event.getCode() == KeyCode.ADD)    )
        {
          event.consume();

          doWebViewZoom(view, prefID, ((event.getCode() == KeyCode.MINUS) || (event.getCode() == KeyCode.SUBTRACT)) ? -1 : 1);
        }
      }
    });

    updateZoomFromPref(view, prefID);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void updateZoomFromPref(WebView view, String prefID)
  {
    view.setZoom(zoomFactors.get(app.prefs.getInt(prefID, zoomFactors.indexOf(100))) / 100.0);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void doWebViewZoom(WebView view, String prefID, int delta)
  {
    int ndx = app.prefs.getInt(prefID, zoomFactors.indexOf(100)) + delta;

    if ((ndx < 0) || (ndx == zoomFactors.size())) return;

    app.prefs.putInt(prefID, ndx);
    view.setZoom(zoomFactors.get(ndx) / 100.0);
    ui.lblStatus.setText("Zoom: " + zoomFactors.get(ndx) + '%');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // The hacky nature of this function is due to the fact that the webview context menu is not publicly accessible
  // See https://bugs.openjdk.java.net/browse/JDK-8090931
  //
  // It is called from a WebView's context-menu-requested handler and edits the first open ContextMenu window,
  // which is the menu WebKit has just opened for that WebView: WebKit shows its menu while handling the mouse
  // event, before the context-menu-requested event fires, and only one context menu is open at a time.
  //
  // WebView.setContextMenuEnabled(false) is not used instead, even for a WebView that needs no menu items,
  // because it also keeps the page from receiving contextmenu events. Record descriptions rely on those: their
  // keyword links act on right-click as on click, and their work and note links open the file on right-click.
  // Disabling the menu only for WebViews whose pages ignore right-clicks today would break silently if one of
  // those pages later handled them.

  public static void setHTMLContextMenu(MenuItem... items)
  {
    Parent parent = nullSwitch(nullSwitch(findFirst(Window.getWindows(), window -> window instanceof ContextMenu),
                                          null, Window::getScene), null, Scene::getRoot);
    if (parent == null) return;

    List<Node> rootChildren = parent.getChildrenUnmodifiable();
    if (rootChildren.isEmpty()) return;

    Node contextMenuContent = nullSwitch(rootChildren.getFirst().lookup(".context-menu"), null,
                                         bridge -> ((Parent)bridge).getChildrenUnmodifiable().getFirst());

    if (contextMenuContent == null) return;

    try
    {
      Class<?> contextMenuContentClass = Class.forName("com.sun.javafx.scene.control.ContextMenuContent"),
               menuItemContainerClass  = Class.forName("com.sun.javafx.scene.control.ContextMenuContent$MenuItemContainer");

      Constructor<?> ctor = menuItemContainerClass.getDeclaredConstructor(contextMenuContentClass, MenuItem.class);

      List<Node> list = ((VBox)contextMenuContentClass.getMethod("getItemsContainer").invoke(contextMenuContent)).getChildren();

      list.clear();

      for (MenuItem item : items)
        list.add((Node) ctor.newInstance(contextMenuContent, item));
    }
    catch (Exception e)
    {
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // This is a workaround for: https://bugs.openjdk.org/browse/JDK-8391779 (fixed in JavaFX 27.0.2 and 28)
  //
  // WebKit's Copy command crashes the JVM if it runs while the page has no selection at all. Editor::canCopy()
  // returns true in that state, and the JavaFX port's Editor::writeSelectionToPasteboard (EditorJava.cpp) then
  // dereferences the empty result of selectedRange(). Tabbing into a WebView that has never been clicked and
  // pressing Ctrl+C is enough. In a read-only page with only a caret, Copy does not crash, but it replaces the
  // clipboard contents with empty text; the fix for JDK-8391779 leaves that unchanged.
  //
  // So every window gets a filter that keeps WebKit's Copy key bindings (EditorClientJava.cpp, which matches
  // modifiers exactly, as KeyCodeCombination does) from reaching a WebView whose selection is not a range.
  // Selection.type is checked rather than isCollapsed because isCollapsed is true for text selected inside an
  // <input>.

  public static void installWebViewCopyGuard()
  {
    KeyCombination copyKeys       = new KeyCodeCombination(KeyCode.C     , KeyCombination.SHORTCUT_DOWN),
                   copyKeysInsert = new KeyCodeCombination(KeyCode.INSERT, KeyCombination.CONTROL_DOWN);

    // A single instance, so adding it again when a window is reshown is a no-op

    EventHandler<KeyEvent> webViewCopyGuard = event ->
    {
      if ((event.getTarget() instanceof WebView webView) && (copyKeys.match(event) || copyKeysInsert.match(event)) &&
          ("Range".equals(webView.getEngine().executeScript("window.getSelection().type")) == false))
        event.consume();
    };

    Window.getWindows().forEach(window -> window.addEventFilter(KeyEvent.KEY_PRESSED, webViewCopyGuard));

    Window.getWindows().addListener((ListChangeListener<Window>) change ->
    {
      while (change.next())
        change.getAddedSubList().forEach(window -> window.addEventFilter(KeyEvent.KEY_PRESSED, webViewCopyGuard));
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static String makeElementID(HDT_Record record)
  {
    return Tag.getTypeTagStr(record.getType()) + record.getID();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static Document jsoupParse(String html)
  {
    return Jsoup.parse(html);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String cssStrToDataURI(String css)
  {
    String base64 = Base64.getEncoder().encodeToString(css.getBytes(StandardCharsets.UTF_8));

    return "data:text/css;base64," + base64;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

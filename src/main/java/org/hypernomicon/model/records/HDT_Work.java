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

package org.hypernomicon.model.records;

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.model.relations.RelationSet.RelationType.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

import java.util.*;
import java.util.function.Predicate;
import java.util.stream.Stream;

import org.hypernomicon.bib.BibEntry;
import org.hypernomicon.bib.data.*;
import org.hypernomicon.dialogs.UpdateISBNsDlgCtrlr;
import org.hypernomicon.model.DatasetAccessor;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.authors.*;
import org.hypernomicon.model.authors.Author.Roles;
import org.hypernomicon.model.items.*;
import org.hypernomicon.model.records.SimpleRecordTypes.HDT_WorkType;
import org.hypernomicon.model.records.SimpleRecordTypes.WorkTypeEnum;
import org.hypernomicon.model.relations.*;
import org.hypernomicon.model.unities.HDT_RecordWithMainText;
import org.hypernomicon.settings.WorkSearchKeySettings;
import org.hypernomicon.settings.WorkSearchKeySettings.WorkSearchKeyConfig;
import org.hypernomicon.util.SplitString;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.view.tabs.WorkTabCtrlr;

//---------------------------------------------------------------------------

public class HDT_Work extends HDT_RecordWithMainText implements HDT_RecordWithFilePath, HDT_RecordWithAuthors<WorkAuthors>, Comparable<HDT_Work>
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final WorkAuthors authors;

  public final List<HDT_Person> authorRecords;
  public final List<HDT_WorkFile> workFiles;

  public final HyperSubjList<HDT_Work    , HDT_Work> subWorks;
  public final HyperSubjList<HDT_MiscFile, HDT_Work> miscFiles;
  public final HyperSubjList<HDT_Argument, HDT_Work> arguments;

  public final HyperObjPointer<HDT_Work, HDT_WorkType> workType;
  public final HyperObjPointer<HDT_Work, HDT_Work> largerWork;

//---------------------------------------------------------------------------

  public HDT_Work(RecordState xmlState, DatasetAccessor<HDT_Work> dataset)
  {
    super(xmlState, dataset);

    authors = new WorkAuthors(getObjList(rtAuthorOfWork), this);

    authorRecords = Collections.unmodifiableList(getObjList(rtAuthorOfWork));
    workFiles     = Collections.unmodifiableList(getObjList(rtWorkFileOfWork));

    subWorks  = getSubjList(rtParentWorkOfWork);
    miscFiles = getSubjList(rtWorkOfMiscFile);
    arguments = getSubjList(rtWorkOfArgument);

    workType   = getObjPointer(rtTypeOfWork);
    largerWork = getObjPointer(rtParentWorkOfWork);
  }

//---------------------------------------------------------------------------

  public WorkTypeEnum getWorkTypeEnum()             { return HDT_WorkType.workTypeIDToEnumVal(workType.getID()); }
  public String getYearStr()                        { return getBibDateInternal().getYearStr(); }
  public BibliographicDate getBibDate()             { return getBibDateInternal(); }
  public String getBibEntryKey()                    { return getBibEntryKeyInternal(); }
  public String getMiscBib()                        { return getTagString(tagMiscBib); }
  public String getDOI()                            { return getTagString(tagDOI); }
  public List<String> getISBNs()                    { return matchISBN(getTagString(tagISBN)); }
  public String getURL()                            { return getTagString(tagWebURL); }
  public boolean canLaunch()                        { return ! (getPath().isEmpty() && getURL().isEmpty()); }

  public void setWorkType(WorkTypeEnum val)         { workType.set(HDT_WorkType.get(val)); }
  public void setBibDate(BibliographicDate bibDate) { updateBibDate(bibDate); }
  public void setBibEntryKey(String str)            { updateBibEntryKey(str); }
  public void setMiscBib(String str)                { updateTagString(tagMiscBib, str); }
  public void setDOI(String str)                    { updateTagString(tagDOI, matchDOI(str)); }
  public void setURL(String str)                    { updateTagString(tagWebURL, str); }

  @Override public HyperPath getPath()              { return workFiles.isEmpty() ? HyperPath.EmptyPath : workFiles.getFirst().getPath(); }
  @Override public WorkAuthors getAuthors()         { return authors; }

  /**
   * {@inheritDoc}
   */
  @Override
  public String defaultChoiceText() { return getBibData().getCellText(true , false); }

  public String yearTitleText    () { return getBibData().getCellText(false, false); }

//---------------------------------------------------------------------------

  public Ternary personIsInFileName(HDT_Person person)                     { return db.getNestedTernary(this, person, tagInFileName); }
  public void setPersonIsInFileName(HDT_Person person, Ternary inFileName) { db.updateNestedTernary(this, person, tagInFileName, inFileName); }
  public Roles personRoles(HDT_Person person)                              { return new Roles(db.getNestedBoolean(this, person, tagEditor), db.getNestedBoolean(this, person, tagTranslator)); }
  public void setPersonRoles(HDT_Person person, Roles roles)               { db.updateNestedBoolean(this, person, tagEditor, roles.isEditor()); db.updateNestedBoolean(this, person, tagTranslator, roles.isTrans()); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // pass -1 to clear the value

  public void setStartPageNum(HDT_WorkFile workFile, int val)
  {
    if (workFile == null)
      updateTagString(tagStartPageNum, val < 0 ? "" : String.valueOf(val));
    else
      db.updateNestedString(this, workFile, tagStartPageNum, val < 0 ? "" : String.valueOf(val));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // pass -1 to clear the value

  public void setEndPageNum(HDT_WorkFile workFile, int val)
  {
    if (workFile == null)
      updateTagString(tagEndPageNum, val < 0 ? "" : String.valueOf(val));
    else
      db.updateNestedString(this, workFile, tagEndPageNum, val < 0 ? "" : String.valueOf(val));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String getStartPageNumStr(HDT_WorkFile workFile)
  {
    return workFile == null ? getStartPageNumStr() : db.getNestedString(this, workFile, tagStartPageNum);
  }

  private String getEndPageNumStr(HDT_WorkFile workFile)
  {
    return workFile == null ? getEndPageNumStr() : db.getNestedString(this, workFile, tagEndPageNum);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String getStartPageNumStr()
  {
    if (workFiles.isEmpty() == false)
      return getStartPageNumStr(workFiles.getFirst());

    if (getURL().startsWith(EXT_1))
      return getTagString(tagStartPageNum);

    return "";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String getEndPageNumStr()
  {
    if (workFiles.isEmpty() == false)
      return getEndPageNumStr(workFiles.getFirst());

    if (getURL().startsWith(EXT_1))
      return getTagString(tagEndPageNum);

    return "";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public int getStartPageNum(HDT_WorkFile workFile) { return parseInt(getStartPageNumStr(workFile), -1); }
  public int getEndPageNum  (HDT_WorkFile workFile) { return parseInt(getEndPageNumStr  (workFile), -1); }
  public int getStartPageNum(                     ) { return parseInt(getStartPageNumStr(        ), -1); }
  public int getEndPageNum  (                     ) { return parseInt(getEndPageNumStr  (        ), -1); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String resultTextForTag(Tag tag, boolean limitTo20Items, boolean engChar)
  {
    return switch (tag)
    {
      case tagStartPageNum -> getStartPageNumStr();
      case tagEndPageNum   -> getEndPageNumStr();
      default              -> super.resultTextForTag(tag, limitTo20Items, engChar);
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String fixCase(String title)
  {
    return db.prefs.getBoolean(PrefKey.SENTENCE_CASE, false) ? sentenceCase(title) : titleCase(title);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static boolean isUnenteredSet(HDT_Work work)
  {
    return (work != null) && (work.getWorkTypeEnum() == WorkTypeEnum.wtUnenteredSet);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void setAuthors(List<ObjectGroup> newGroups)
  {
    boolean theSame = true;

    if (newGroups.size() != authors.size())
      theSame = false;
    else
    {
      for (int ndx = 0; ndx < newGroups.size(); ndx++)
        if (authors.get(ndx).equalsObjGroup(newGroups.get(ndx)) == false)
          theSame = false;
    }

    if (theSame) return;

    authors.update(newGroups);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void setLargerWork(int newID, boolean noIsbnUpdate)
  {
    if (largerWork.getID() == newID) return;

    largerWork.setID(newID);

    if (newID < 1) return;
    HDT_Work largerWorkRec = db.works.getByID(newID);

    /* ********************************************* */
    /*          Update ISBNs                         */
    /* ********************************************* */

    if (noIsbnUpdate == false)
    {
      List<String> ISBNs = getISBNs(), lwISBNs = largerWorkRec.getISBNs();

      boolean notAllInLW = ISBNs  .stream().anyMatch(Predicate.not(lwISBNs::contains)),
              notAllInSW = lwISBNs.stream().anyMatch(Predicate.not(ISBNs  ::contains));

      if ((notAllInLW == false) && notAllInSW)
      {
        nonInteractivelyUpdateISBNsForThisWorkAndDescendants(largerWorkRec.getTagString(tagISBN));
      }
      else if (notAllInLW)
      {
        interactivelyUpdateISBNsForThisWorkAndDescendants(largerWorkRec);
      }
    }

    if (largerWorkRec.workFiles.isEmpty()) return;

    /* ********************************************* */
    /*          Update work files                    */
    /* ********************************************* */

    if (workFiles.isEmpty())
    {
      largerWorkRec.workFiles.forEach(workFile -> addWorkFile(workFile.getID()));
      return;
    }

    if ((workFiles.size() != largerWorkRec.workFiles.size()) || (new HashSet<>(largerWorkRec.workFiles).containsAll(workFiles) == false))
    {
      String msg = workFiles.size() == 1 ? " file is " : " files are ";
      if (confirmDialog("Currently, " + workFiles.size() + msg + "attached to the child work. Replace with parent work file(s)?", false))
      {
        getObjList(rtWorkFileOfWork).clear();
        largerWorkRec.workFiles.forEach(workFile -> addWorkFile(workFile.getID()));
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void replaceWorkFile(HDT_WorkFile oldWorkFile, HDT_WorkFile workFile)
  {
    HyperObjList<HDT_Work, HDT_WorkFile> workFileList = getObjList(rtWorkFileOfWork);

    int ndx = workFileList.indexOf(oldWorkFile);

    if (ndx > -1)
      workFileList.set(ndx, workFile);

    subWorks.forEach(childWork -> childWork.replaceWorkFile(oldWorkFile, workFile));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static HDT_Work sourceUnenteredWork = null;

  public void addWorkFile(int newID)
  {
    HDT_WorkFile workFile = db.workFiles.getByID(newID);

    getObjList(rtWorkFileOfWork).add(workFile);
    clearExtFilePageNums();

    workFile.works.forEach(work ->
    {
      if ((work.getID() != getID()) && isUnenteredSet(work) &&
        ((sourceUnenteredWork == work) || confirmDialog("Okay to remove the file from the the unentered set of work files: \"" + work.name() + "\"?", false)))
          db.getObjectList(rtWorkFileOfWork, work, true).remove(workFile);
    });

    subWorks.stream().filter(childWork -> childWork.workFiles.isEmpty())
                     .forEachOrdered(childWork -> childWork.addWorkFile(newID));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void clearExtFilePageNums()
  {
    updateTagString(tagStartPageNum, "");
    updateTagString(tagEndPageNum  , "");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void launch(int pageNum)
  {
    if (workFiles.isEmpty() && getURL().isBlank()) return;

    viewNow();

    if (pageNum < 1) pageNum = getStartPageNum();

    if (getPath().isEmpty() == false)
    {
      launchWorkFile(filePath(), pageNum);
      return;
    }

    String url = getURL();

    if (url.startsWith(EXT_1) && (db.extPath() == null))
    {
      warningPopup(WorkTabCtrlr.NO_EXT_PATH_MESSAGE);
      return;
    }

    FilePath filePath = db.resolveExtFilePath(url);

    if (FilePath.isEmpty(filePath))
      openWebLink(url);
    else
      launchWorkFile(filePath, pageNum);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static boolean hasLaunchableWork(List<HDT_Work> works)
  {
    return works.stream().anyMatch(HDT_Work::canLaunch);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static HDT_Work getLaunchableWork(Iterable<HDT_Work> works)
  {
    HDT_Work work = findFirst(works, HDT_Work::pathNotEmpty);
    if (work == null)
      work = findFirst(works, wrk -> wrk.getURL().isEmpty() == false);

    return work;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String addFileIndicator(String str, HDT_RecordWithPath record)
  {
    if (record == null) return str;

    String indicator = getFileIndicator(record);

    return indicator.isBlank() ? str : (str + " (" + indicator + ')').strip();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static String getFileIndicator(HDT_RecordWithPath record)
  {
    if (record == null) return "";

    FilePath filePath = record.filePath();
    if (FilePath.isEmpty(filePath) == false)
      return filePath.getExtensionOnly().toLowerCase();

    if (record.getType() == hdtWork)
    {
      HDT_Work work = (HDT_Work)record;

      if (work.getURL().isBlank() == false)
        return nullSwitch(db.resolveExtFilePath(work.getURL()), "web", filePath2 -> filePath2.getExtensionOnly().toLowerCase());
    }

    return "";
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void interactivelyUpdateISBNsForThisWorkAndDescendants(HDT_Work orig)
  {
    List<HDT_Work> list = new ArrayList<>();

    addThisWorkAndDescendantsToList(list);

    list.remove(orig);

    orig.offerISBNsTo(list);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asks in a dialog which of the works should get this work's ISBNs (all are checked to begin with), and
   * gives them to the ones chosen.
   * @param works The works to offer the ISBNs to; if there are none, nothing is shown
   */
  public void offerISBNsTo(Collection<HDT_Work> works)
  {
    if (works.isEmpty()) return;

    UpdateISBNsDlgCtrlr dlg = new UpdateISBNsDlgCtrlr(this, works);

    if (dlg.showModal() == false) return;

    String isbnStr = getTagString(tagISBN);

    dlg.worksToUpdate().forEach(work -> work.updateTagString(tagISBN, isbnStr));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The works related to this one as the "Update ISBNs" dialog counts them: its topmost larger work and every
   * work under that, other than this one
   * @return The related works
   */
  public List<HDT_Work> relatedWorks()
  {
    HDT_Work ancestor = this;

    while (ancestor.largerWork.isNotNull())
      ancestor = ancestor.largerWork.get();

    List<HDT_Work> list = new ArrayList<>();

    ancestor.addThisWorkAndDescendantsToList(list);

    list.remove(this);

    return list;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The related works (see {@link #relatedWorks}) whose ISBNs are not the same as this work's
   * @return The works
   */
  public List<HDT_Work> relatedWorksWithOtherISBNs()
  {
    Set<String> ownISBNs = new HashSet<>(getISBNs());

    return relatedWorks().stream().filter(work -> new HashSet<>(work.getISBNs()).equals(ownISBNs) == false).toList();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void addThisWorkAndDescendantsToList(List<HDT_Work> list)
  {
    list.add(this);

    for (HDT_Work subWork : subWorks)
      subWork.addThisWorkAndDescendantsToList(list);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void nonInteractivelyUpdateISBNsForThisWorkAndDescendants(String newISBNs)
  {
    updateTagString(tagISBN, newISBNs);

    subWorks.forEach(child -> child.nonInteractivelyUpdateISBNsForThisWorkAndDescendants(newISBNs));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void setISBNs(List<String> list) { setISBNs(list, true); }

  /**
   * Sets the work's ISBNs to the valid ones found in the list.
   * @param list The ISBNs
   * @param offerToRelatedWorks Whether, if the ISBNs change, to ask in a dialog which of the other works under
   *                            the same topmost larger work should get the same ISBNs
   */
  public void setISBNs(List<String> list, boolean offerToRelatedWorks)
  {
    List<String> allIsbns = new ArrayList<>();

    list.forEach(isbn -> matchISBN(isbn, allIsbns));

    List<String> curISBNs = getISBNs();

    if (new HashSet<>(curISBNs).equals(new HashSet<>(allIsbns)))
      return;

    String isbnStr = String.join("; ", allIsbns);

    updateTagString(tagISBN, isbnStr);

    if (offerToRelatedWorks)
      offerISBNsTo(relatedWorks());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public BibData getBibData()
  {
    String entryKey = getBibEntryKey();

    if (strNotNullOrEmpty(entryKey))
    {
      BibData bibData = db.getBibEntryByKey(entryKey);
      if (bibData != null) return bibData;
    }

    return new WorkBibData(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates a new entry of the given type in the linked reference manager library and assigns
   * it to this work. Anything about to write bibliographic data that only an entry can hold
   * (publisher, journal title, volume, and so on) has to do this first: written to the work's
   * own bibliographic data, such fields are dropped.
   * @param entryType The type of the new entry
   * @return The new entry
   */
  public BibEntry<?, ?> assignNewBibEntry(EntryType entryType)
  {
    BibEntry<?, ?> entry = db.getBibLibrary().addEntry(entryType);

    setBibEntryKey(entry.getKey());

    return entry;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean canPreview()
  {
    return FilePath.isEmpty(filePathIncludeExt()) == false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public FilePath filePathIncludeExt()
  {
    return workFiles.isEmpty() ? db.resolveExtFilePath(getURL()) : filePath();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // This function is similar to BibEntry.comparator()

  @Override public int compareTo(HDT_Work otherWork)
  {
    if (otherWork == null) return 1;

    int cResult, numAuthors = Math.max(getAuthors().size(), otherWork.getAuthors().size());

    for (int ndx = 0; ndx < numAuthors; ndx++)
    {
      if ((ndx >= getAuthors().size()) || (ndx >= otherWork.getAuthors().size()))
        return getAuthors().size() - otherWork.getAuthors().size();

      cResult = getAuthors().get(ndx).compareTo(otherWork.getAuthors().get(ndx));
      if (cResult != 0) return cResult;
    }

    cResult = getBibDate().compareTo(otherWork.getBibDate());
    if (cResult != 0) return cResult;

    return getSortKey().compareTo(otherWork.getSortKey());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static Author getSingleAuthorForSearchKey(List<? extends Author> authors)
  {
    for (Author author : authors) if (author.getIsAuthor()           && (author.getPerson() != null)) return author;
    for (Author author : authors) if ((author.getIsTrans() == false) && (author.getPerson() != null)) return author;
    for (Author author : authors) if (author.getIsAuthor()           && (author.getPerson() == null)) return author;
    for (Author author : authors) if ((author.getIsTrans() == false) && (author.getPerson() == null)) return author;
    for (Author author : authors) if                                    (author.getPerson() != null)  return author;
    for (Author author : authors) if                                    (author.getPerson() == null)  return author;

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public String makeWorkSearchKey(boolean addLetter, boolean keyWorkLink)
  {
    return makeWorkSearchKey(getAuthors().stream(), getYearStr(), addLetter, keyWorkLink);
  }

  public String makeWorkSearchKey(Stream<? extends Author> authorsToUse, String yearToUse, boolean addLetter, boolean keyWorkLink)
  {
    List<? extends Author> list = authorsToUse.toList();

    if (collEmpty(list) || strNullOrBlank(yearToUse))
      return "";

    list = Author.representativeAuthors(list);

    WorkSearchKeySettings settings = WorkSearchKeySettings.loadFromPrefNode();
    String singleAuthorName = getSingleAuthorForSearchKey(list).singleName();

    return settings.format(list.stream().map(Author::singleName).toList(), singleAuthorName, yearToUse, addLetter, this, keyWorkLink);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String makeKeyWorkSearchKey()
  {
    String searchKey = makeWorkSearchKey(true, true);

    if (searchKey.isEmpty() == false)
      return searchKey;

    String title = new SplitString(name(), ':').next().strip();
    if (title.isBlank())
      return "Work ID=" + getID();

    if ((getYearStr().isBlank() == false) || largerWork.isNull())
      return makeKeyFromYearAndTitle();

    String lwTitle = new SplitString(largerWork.get().name(), ':').next().strip();
    if (lwTitle.isBlank())
      return makeKeyFromYearAndTitle();

    String lwSearchKey = largerWork.get().makeWorkSearchKey(true, true);

    if (lwSearchKey.isEmpty())
      lwSearchKey = new SplitString(largerWork.get().getSearchKey(), ';').next();

    if (lwSearchKey.isEmpty())
      lwSearchKey = largerWork.get().makeKeyFromYearAndTitle();

    return title + " in " + lwSearchKey;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String makeKeyFromYearAndTitle()
  {
    String title = new SplitString(name(), ':').next().strip();

    if (title.isBlank())
      return "";

    if (getYearStr().isBlank())
      return title;

    WorkSearchKeySettings settings = WorkSearchKeySettings.loadFromPrefNode();
    WorkSearchKeyConfig configToUse = settings.stream().filter(keyConfig -> keyConfig.multipleAuthors == false).findFirst().orElse(settings.getFirst());

    return switch (configToUse.parentheses)
    {
      case aroundAll  -> '(' + getYearStr() + ' '  + title + ')';
      case aroundYear -> '(' + getYearStr() + ") " + title;
      default         -> getYearStr() + ' ' + title;
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

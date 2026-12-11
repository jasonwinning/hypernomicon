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

package org.hypernomicon.bib;

import static org.hypernomicon.Const.*;
import static org.hypernomicon.bib.data.BibField.BibFieldEnum.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.model.records.HDT_RecordBase.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.util.UIUtil.*;

import java.util.*;

import org.hypernomicon.bib.authors.BibAuthors;
import org.hypernomicon.bib.data.BibData;
import org.hypernomicon.bib.data.BibField.BibFieldEnum;
import org.hypernomicon.bib.data.EntryType;
import org.hypernomicon.bib.mendeley.MendeleyDocument;
import org.hypernomicon.bib.mendeley.MendeleyWrapper;
import org.hypernomicon.bib.zotero.ZoteroItem;
import org.hypernomicon.bib.zotero.ZoteroWrapper;
import org.hypernomicon.model.authors.Author;
import org.hypernomicon.model.items.BibliographicDate;
import org.hypernomicon.model.records.HDT_Work;
import org.hypernomicon.model.records.SimpleRecordTypes.HDT_WorkType;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

//---------------------------------------------------------------------------

/**
 * An entry of the reference manager library, an item in Zotero or a document in Mendeley, as Hypernomicon
 * holds it: the JSON the server sent for it ({@code jObj}) and, beside it, the server's version as last
 * seen ({@code backupItem}, an entry of the same class flagged {@code thisIsBackup}), against which
 * {@link #isSynced} detects local changes and which the merge dialog shows next to the local data when
 * the server and Hypernomicon have both changed an entry.
 * <p>
 * An entry is a {@link BibData}, so the rest of the application reads and writes its fields as it does
 * any other bibliographic data. An entry may be linked to a work record, which stores the entry's key:
 * the fields a work record holds itself (title, authors, editors and translators, date, DOI, URL, ISBNs,
 * miscellaneous information and the work type) are then read from and written to the record, and only
 * the others, publisher, volume and so on (see
 * {@link org.hypernomicon.bib.data.BibField.BibFieldEnum#requiresBibEntry}), live in the JSON. Each
 * subclass's {@link #exportStandaloneJsonObj} builds the complete object for the server by writing the
 * work's fields back into a copy of the JSON. Text read from the JSON is composed to NFC on the way out
 * (see {@link BibData#setStr}); the JSON itself stays as the reference manager sent it.
 * <p>
 * The entries for a book and for its chapters are related: {@code updateRelative} carries an entry's
 * publication details, the shared title and the book's authors to a parent, child or sibling entry
 * ({@code RelatedBibEntry}).
 * <p>
 * The two type parameters let a {@link LibraryWrapper} and the entries it holds refer to each other by
 * their concrete classes: {@code BibEntry_T} is the subclass itself, {@code BibCollection_T} the
 * collection class of the same reference manager.
 */
public abstract class BibEntry<BibEntry_T extends BibEntry<BibEntry_T, BibCollection_T>, BibCollection_T extends BibCollection> extends BibData implements BibEntity
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected final boolean thisIsBackup;
  protected JsonObj jObj;
  protected BibEntry<BibEntry_T, BibCollection_T> backupItem = null;
  private final LibraryWrapper<BibEntry_T, BibCollection_T> libWrapper;
  private final BibEntry_T thisEntry;
  private boolean withholdISBNOffer = false;

  /**
   * This function assumes that authors is set as if it came from calling getAuthors() on the parent BibData.
   * @param authors The authors of the parent work.
   */
  protected abstract void setParentAuthorsFrom(BibAuthors authors);

  protected abstract void syncBookAuthorsTo(RelatedBibEntry relative);
  protected abstract JsonArray getCollJsonArray();
  protected abstract boolean isNewEntry();
  protected abstract boolean authorsChanged();
  protected abstract void updateJsonObj(JsonObj jObj);
  public abstract String getURLtoViewEntryInRefMgr();
  public abstract List<String> getReportFieldOrder();
  public abstract BibliographicDate getDateFromJson();
  protected abstract String getUserID();

  /**
   * The entry as one complete JSON object: a copy of the data the server sent with the fields a linked work
   * record holds written into it, so that the object stands alone. An upload sends it, and the merge dialog
   * and the related-entry update read it.
   * @param forServer true to shape the object as the server's write API takes it (a Zotero item then has only
   *                  the fields of its item type, with the date in the form Zotero recognizes; a Mendeley
   *                  document patch nulls the values being cleared and omits the keys a client may not write);
   *                  false for a complete standalone copy
   * @return a new object; the entry's own JSON is not changed
   */
  public abstract JsonObj exportStandaloneJsonObj(boolean forServer);

//---------------------------------------------------------------------------

  @SuppressWarnings("unchecked")
  public BibEntry(LibraryWrapper<BibEntry_T, BibCollection_T> libWrapper, boolean thisIsBackup)
  {
    this.libWrapper = libWrapper;
    this.thisIsBackup = thisIsBackup;

    jObj = new JsonObj();
    thisEntry = (BibEntry_T)this;
  }

//---------------------------------------------------------------------------

  public int numericID()                      { return getLibrary().numericID(getKey()); }
  public boolean linkedToWork()               { return (thisIsBackup != true) && (getWork() != null); }

  @SuppressWarnings("unchecked")
  protected final <T extends LibraryWrapper<BibEntry_T, BibCollection_T>> T getLibrary() { return (T)libWrapper; }

  /** Whether setting the linked work's ISBNs offers them to its related works: not during {@link #writeWithoutISBNOffer}. */
  protected final boolean offerISBNsToRelatedWorks() { return withholdISBNOffer == false; }

  @Override public HDT_Work getWork()         { return thisIsBackup ? null  : db.getWorkByBibEntryKey(getKey()); }
  @Override public HDT_WorkType getWorkType() { return linkedToWork() ? getWork().workType.get() : EntryType.toWorkType(getEntryType()); }

  @Override protected void setWorkType(HDT_WorkType workType) { if (linkedToWork()) getWork().workType.set(workType); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("unchecked")
  public static <Entry_T extends BibEntry<Entry_T, Collection_T>, Collection_T extends BibCollection> Entry_T create(LibraryWrapper<Entry_T, Collection_T> libWrapper, JsonObj jObj, boolean thisIsBackup)
  {
    return (Entry_T) switch (libWrapper.type())
    {
      case ltMendeley -> new MendeleyDocument((MendeleyWrapper) libWrapper, jObj, thisIsBackup);
      case ltZotero   -> new ZoteroItem      ((ZoteroWrapper  ) libWrapper, jObj, thisIsBackup);
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("unchecked")
  public static <Entry_T extends BibEntry<Entry_T, Collection_T>, Collection_T extends BibCollection> Entry_T create(LibraryWrapper<Entry_T, Collection_T> libWrapper, EntryType entryType)
  {
    return (Entry_T) switch (libWrapper.type())
    {
      case ltMendeley -> new MendeleyDocument((MendeleyWrapper) libWrapper, entryType);
      case ltZotero   -> new ZoteroItem      ((ZoteroWrapper  ) libWrapper, entryType);
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * This should be called if Hypernomicon says an entry changed but the server says it didn't.
   */
  public void mergeWithBackupCopy()
  {
    update(backupItem.jObj, true, false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Runs writes to this entry during which a linked work takes the ISBNs it is given without the dialog that
   * offers them to the other works under its topmost larger work (see {@link HDT_Work#setISBNs(List, boolean)}).
   * It is for writes that already settle which works get which ISBNs:
   * <ul>
   * <li>A sync's writes (the server's values, and the merge dialog's result when the server and Hypernomicon have
   * both changed the entry), so that each work gets its own entry's ISBNs. A sync goes through the entries in no
   * set order, and offering one entry's ISBNs to the related works partway through could overwrite a change
   * made here that has not been uploaded yet, or turn the server's change to a related entry handled later into
   * a conflict needing a merge.</li>
   * <li>The book data copied to related entries (see {@link #updateRelatives}), where the entries being
   * updated are the ones chosen.</li>
   * </ul>
   * @param writes The writes
   */
  void writeWithoutISBNOffer(Runnable writes)
  {
    withholdISBNOffer = true;

    try
    {
      writes.run();
    }
    finally
    {
      withholdISBNOffer = false;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * {@inheritDoc}
   * <p>
   * An entry also takes its backup copy from the data: an object read from the library file carries the
   * copy nested under {@code backupItem}, where {@link #saveToJsonArray} put it, while data from the server
   * is its own copy. A backup copy keeps none of its own.
   * <p>
   * When the data is the server's current version and the entry is linked to a work record, the fields
   * the record stores (title, ISBNs, miscellaneous information, DOI, date, and the URL unless the record's
   * URL has the {@code ext1://} prefix) are set from the server's values, the ISBNs without offering them to
   * related works (see {@link #writeWithoutISBNOffer}). If the authors differ from the record's as well, the
   * merge dialog is opened for them, unless the caller is about to open it anyway.
   */
  @Override public final void update(JsonObj jObj, boolean updatingExistingDataFromServer, boolean preMerge)
  {
    updateJsonObj(jObj);

    if (thisIsBackup)
    {
      jObj.remove("backupItem");
      return;
    }

    JsonObj jBackupObj;

    if (jObj.containsKey("backupItem"))
    {
      jBackupObj = jObj.getObj("backupItem");
      jObj.remove("backupItem");
    }
    else
      jBackupObj = jObj.deepCopy();

    backupItem = create(libWrapper, jBackupObj, true);

    if ((updatingExistingDataFromServer == false) || (linkedToWork() == false)) return;

    writeWithoutISBNOffer(() ->
    {
      setMultiStr(bfTitle, backupItem.getMultiStr(bfTitle));
      setMultiStr(bfISBNs, backupItem.getMultiStr(bfISBNs));
      setMultiStr(bfMisc, backupItem.getMultiStr(bfMisc));
      setStr(bfDOI, backupItem.getStr(bfDOI));
      setDate(backupItem.getDate());

      String url = getStr(bfURL);
      if (url.startsWith(EXT_1) == false)
        setStr(bfURL, backupItem.getStr(bfURL));
    });

    if (preMerge) return; // authors always get updated during merge

    if (authorsChanged() == false) return;

    libWrapper.doMerge(thisEntry, jBackupObj);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public final BibliographicDate getDate()
  {
    return linkedToWork() ? getWork().getBibDate() : getDateFromJson();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  List<String> getCollKeys(boolean deletedOK)
  {
    JsonArray collArray = getCollJsonArray();

    return (collArray != null) && ((getLibrary().getTrash().contains(this) == false) || deletedOK) ?
      JsonArray.toStrArrayList(collArray)
    :
      new ArrayList<>();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void saveToJsonArray(JsonArray jArr)
  {
    if (thisIsBackup) return;

    JsonObj jObjToSave = jObj.deepCopy();

    if (backupItem != null)
      jObjToSave.put("backupItem", backupItem.jObj);

    jArr.add(jObjToSave);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected final void setEntryType(EntryType entryType)
  {
    if (entryType == getEntryType()) return;

    throw new UnsupportedOperationException("change bibliographic entry type");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void unassignWork()
  {
    HDT_Work work = getWork();
    if (work == null) return;

    work.setBibEntryKey("");

    BibData bd = work.getBibData();

    setStr(bfDOI, bd.getStr(bfDOI));
    setDate(bd.getDate());
    setStr(bfURL, bd.getStr(bfURL));
    setMultiStr(bfISBNs, bd.getMultiStr(bfISBNs));
    setMultiStr(bfMisc, bd.getMultiStr(bfMisc));
    setTitle(bd.getStr(bfTitle));

    setAllAuthors(bd.getAuthors());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public int hashCode()
  {
    final int prime = 31;
    int result = 1;
    result = prime * result + (getKey() == null ? 0 : getKey().hashCode());
    result = prime * result + (thisIsBackup ? 1231 : 1237);
    return result;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public boolean equals(Object obj)
  {
    if (this == obj) return true;
    if (obj == null) return false;
    if (getClass() != obj.getClass()) return false;
    BibEntry<?, ?> other = (BibEntry<?, ?>) obj;

    return Objects.equals(getKey(), other.getKey()) && (thisIsBackup == other.thisIsBackup);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // This function is similar to HDT_Work.compareTo

  public static Comparator<BibEntry<?, ?>> comparator()
  {
    return (e1, e2) ->
    {
      List<Author> authors1 = Author.representativeAuthors(e1.getAuthors().normalizedList(false)),
                   authors2 = Author.representativeAuthors(e2.getAuthors().normalizedList(false));

      int cResult, numAuthors = Math.max(authors1.size(), authors2.size());

      for (int ndx = 0; ndx < numAuthors; ndx++)
      {
        if ((ndx >= authors1.size()) || (ndx >= authors2.size()))
          return authors1.size() - authors2.size();

        cResult = authors1.get(ndx).getName().compareTo(authors2.get(ndx).getName());
        if (cResult != 0) return cResult;
      }

      cResult = e1.getDate().compareTo(e2.getDate());

      return cResult != 0 ?
        cResult
      :
        makeSortKeyByType(e1.getStr(bfTitle), hdtWork).compareTo(makeSortKeyByType(e2.getStr(bfTitle), hdtWork));
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected enum BibEntryRelation { Parent, Sibling, Child }

  protected record RelatedBibEntry(BibEntryRelation relation, BibEntry<?, ?> entry) { }

//---------------------------------------------------------------------------

  /**
   * The book data that {@link #updateRelative} copies to a relative: each of the relative's fields, mapped to
   * the field of this entry whose value it takes. The book's title is a child's container title, and the
   * other way round.
   * @param relation How the relative is related to this entry
   * @return The fields, in the order a confirmation lists them
   */
  private static Map<BibFieldEnum, BibFieldEnum> bookFields(BibEntryRelation relation)
  {
    Map<BibFieldEnum, BibFieldEnum> fields = new LinkedHashMap<>();

    switch (relation)
    {
      case Child   -> fields.put(bfContainerTitle, bfTitle);
      case Parent  -> fields.put(bfTitle, bfContainerTitle);
      case Sibling -> fields.put(bfContainerTitle, bfContainerTitle);
    }

    for (BibFieldEnum field : List.of(bfVolume, bfPublisher, bfPubLoc, bfEdition, bfISBNs))
      fields.put(field, field);

    return fields;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Copies this entry's book data to each of the relatives, values and blanks alike, so that the data stays
   * that of one edition; see {@link #updateRelative}. If that would clear a field that has a value in any of
   * them, asks first, naming the fields.
   * @param relatives The related entries
   * @return false if the user declined, in which case nothing was copied
   */
  boolean updateRelatives(List<RelatedBibEntry> relatives)
  {
    List<String> clearedLines = new ArrayList<>();

    relatives.forEach(relative ->
    {
      List<String> clearedFields = bookFields(relative.relation).entrySet().stream()
        .filter(field -> relative.entry.fieldNotEmpty(field.getKey()) && (fieldNotEmpty(field.getValue()) == false))
        .map(field -> field.getKey().getUserFriendlyName())
        .toList();

      if (clearedFields.isEmpty() == false)
        clearedLines.add(relative.entry.getCellText(false, false) + ": " + String.join(", ", clearedFields));
    });

    if (clearedLines.isEmpty() == false)
    {
      String msg = '"' + getCellText(false, false) + "\" has no value for some of the book data\n" +
                   "that would be copied from it, so these fields would be cleared:\n\n" +
                   String.join("\n", clearedLines) + "\n\nCopy the book data anyway?";

      if (confirmDialog(msg, false) == false)
        return false;
    }

    relatives.forEach(this::updateRelative);

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Copies this entry's book data (see {@link #bookFields}) and book authors to the relative. A linked
   * relative's work takes the ISBNs without the dialog that offers them to the rest of its family: the
   * caller has chosen the entries to update.
   * @param relative The related entry
   */
  protected void updateRelative(RelatedBibEntry relative)
  {
    relative.entry.writeWithoutISBNOffer(() -> bookFields(relative.relation).forEach((destField, srcField) ->
    {
      if (srcField.isMultiLine())
        relative.entry.setMultiStr(destField, getMultiStr(srcField));
      else
        relative.entry.setStr(destField, getStr(srcField));
    }));

    syncBookAuthorsTo(relative);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

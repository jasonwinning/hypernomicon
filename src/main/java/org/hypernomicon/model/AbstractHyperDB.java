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

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.HDI_Schema.HyperDataCategory.*;
import static org.hypernomicon.model.Tag.*;
import static org.hypernomicon.model.records.SimpleRecordTypes.WorkTypeEnum.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.model.relations.RelationSet.RelationType.*;
import static org.hypernomicon.util.PopupDialog.DialogResult.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.model.relations.RelationSet.*;

import java.io.*;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.*;
import java.time.Instant;
import java.time.format.DateTimeParseException;
import java.util.*;
import java.util.Map.Entry;
import java.util.function.Consumer;
import java.util.function.Predicate;
import java.util.prefs.*;
import java.util.stream.Stream;

import static java.util.stream.Collectors.*;

import javax.xml.stream.*;
import javax.xml.stream.events.*;

import org.apache.commons.io.FilenameUtils;
import org.apache.commons.lang3.compare.ComparableUtils;
import org.apache.commons.lang3.mutable.MutableBoolean;

import org.json.simple.parser.ParseException;

import com.google.common.collect.*;

import javafx.beans.property.Property;
import javafx.beans.property.SimpleObjectProperty;
import javafx.concurrent.Worker.State;

import org.hypernomicon.*;
import org.hypernomicon.bib.*;
import org.hypernomicon.bib.LibraryWrapper.LibraryType;
import org.hypernomicon.bib.auth.BibAuthKeys;
import org.hypernomicon.bib.mendeley.auth.MendeleyAuthKeys;
import org.hypernomicon.bib.mendeley.MendeleyWrapper;
import org.hypernomicon.bib.zotero.auth.ZoteroAuthKeys;
import org.hypernomicon.bib.zotero.ZoteroWrapper;
import org.hypernomicon.fts.FullTextIndexer;
import org.hypernomicon.fts.IndexEvent;
import org.hypernomicon.model.Exceptions.*;
import org.hypernomicon.model.HDI_Schema.HyperDataCategory;
import org.hypernomicon.model.authors.RecordAuthors;
import org.hypernomicon.model.data.HyperDataset;
import org.hypernomicon.model.items.*;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.records.HDT_Verdict.HDT_ArgumentVerdict;
import org.hypernomicon.model.records.HDT_Verdict.HDT_PositionVerdict;
import org.hypernomicon.model.records.SimpleRecordTypes.*;
import org.hypernomicon.model.relations.*;
import org.hypernomicon.model.searchKeys.*;
import org.hypernomicon.model.unities.*;
import org.hypernomicon.util.*;
import org.hypernomicon.util.PopupDialog.DialogResult;
import org.hypernomicon.util.file.*;
import org.hypernomicon.util.file.deletion.FileDeletion;
import org.hypernomicon.util.prefs.XmlSupport;
import org.hypernomicon.view.HyperFavorites;

//---------------------------------------------------------------------------

public abstract class AbstractHyperDB
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public abstract FilePath getRequestMessageFilePath (boolean useAppPrefs);
  public abstract FilePath getResponseMessageFilePath(boolean useAppPrefs);
  public abstract FilePath getLockFilePath           (boolean useAppPrefs);

  /**
   * Retrieves the owner of the lock from the lock file.
   * <p>
   * This method attempts to read the first line of the lock file, which is
   * presumed to contain the owner's information. If the lock file does not
   * exist or an IOException occurs during the reading process, it returns
   * "[Unknown]". If the lock file is empty, it returns {@code null}.
   * </p>
   *
   * @return The owner of the lock if available; "[Unknown]" if an IOException occurs;
   *         {@code null} if the file does not exist or is empty.
   */
  public abstract String getLockOwner();

  /**
   * Retrieves the owner of the lock from the lock file, provided it's not the current computer.
   * <p>
   * This method first calls {@link #getLockOwner()} to obtain the lock owner's name.
   * If the owner is not {@code null} and it is not the current computer, it returns the owner's name.
   * If the owner is {@code null} or the current computer, it deletes the lock file and message files.
   * </p>
   *
   * @return The lock owner's name if it is not the current computer; {@code null} otherwise.
   */
  public abstract String getOtherLockOwner();
  public abstract FilePath extPath();
  public abstract void updateMainTextTemplate(RecordType recordType, String html) throws IOException;
  public abstract String getMainTextTemplate(RecordType recordType);

  protected abstract void lock() throws IOException;
  protected abstract void unlock();
  protected abstract void updateFilenameRules() throws IOException;

  abstract MentionsIndex createMentionsIndex(List<Runnable> completeHandlers);

  /**
   * Updates the temp file with information about running instances of Hypernomicon
   * on this computer
   * @param newRootFilePath Currently open database folder for this instance
   */
  protected abstract void updateRunningInstancesFile(FilePath newRootFilePath);

  protected abstract void saveSourcePathToSystemSettings(String newPathStr);
  protected abstract FolderTreeWatcher getFolderTreeWatcher();
  public abstract FullTextIndexer getFullTextIndexer();

  /**
   * Traverse through all folder records and show a popup warning for any
   * folder that no longer exists on the file system.<br>
   * This is intended to be called during database load.
   */
  protected abstract void checkWhetherFoldersExist();
  protected abstract void loadMainTextTemplates();
  protected abstract void populateFilePathRegistry();

  /**
   * Prune the {@link DatabaseRegistry} entries and full-text
   * index folders of other databases that have not been found for too long. Called during load,
   * once this database's ID is settled.
   */
  protected abstract void garbageCollectDatabaseRegistry();

  /**
   * Reads the settings file into {@link #prefs}, with {@link #readSettingsFromStream}. It runs before
   * the records are brought online, so the integrity check can warn about files that are out of
   * step before they cause errors; {@link #applySettings} then does the part that needs the records.
   */
  protected abstract void readSettings() throws HyperDataException;

  /**
   * Check this database's DBID against the DatabaseRegistry to detect
   * moves and copies. Called after settings are loaded. Assigns a
   * new DBID if this database doesn't have one yet.
   * @return true to continue loading; false to abort
   */
  protected abstract boolean checkDatabaseIdentity();
  protected abstract boolean loadFromXMLFiles(List<FilePath> xmlFileList, boolean creatingNew, EnumMap<RecordType, VersionNumber> recordTypeToDataVersion, SetMultimap<Integer, Integer> workIDtoInvIDs);
  protected abstract boolean bringAllRecordsOnline();
  protected abstract boolean checkChecksums();

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public enum DBState
  {
    CLOSED,
    LOADING,
    LOADED_BUT_OFFLINE,
    ONLINE,
    UNRECOVERABLE_ERROR
  }

  @FunctionalInterface
  public interface ChangeRecordIDHandler { void changeRecordID(HDT_Record record, int newID); }

  private final EnumMap<RecordType, HyperDataset<? extends HDT_Record>> datasets = new EnumMap<>(RecordType.class);
  private final EnumMap<RecordType, DatasetAccessor<? extends HDT_Record>> accessors = new EnumMap<>(RecordType.class);

  private final EnumMap<RelationType, RelationSet<? extends HDT_Record, ? extends HDT_Record>> relationSets = new EnumMap<>(RelationType.class);
  private final EnumMap<RelationType, Boolean> relTypeToIsMulti = new EnumMap<>(RelationType.class);
  private final EnumMap<Tag, EnumSet<RecordType>> tagToSubjType = new EnumMap<>(Tag.class);

  private final List<Consumer<HDT_Record>> recordDeleteHandlers          = new ArrayList<>(),
                                           recordModifyHandlers          = new ArrayList<>();
  private final List<Runnable>             dbCloseHandlers               = new ArrayList<>(),
                                           dbLoadedHandlers              = new ArrayList<>(),
                                           dbPreChangeHandlers           = new ArrayList<>(),
                                           dbMentionsNdxCompleteHandlers = new ArrayList<>(),
                                           bibChangedHandlers            = new ArrayList<>();

  private final List<ChangeRecordIDHandler> changeRecordIDHandlers = new ArrayList<>();

  protected final EnumMap<RecordType, String> mainTextTemplates = new EnumMap<>(RecordType.class);
  protected final Map<String, String> xmlChecksums = new HashMap<>();

  private final SearchKeys searchKeys = new SearchKeys();
  private final MentionsIndex mentionsIndex = createMentionsIndex(dbMentionsNdxCompleteHandlers);
  private final SetMultimap<HDT_RecordWithAuthors<? extends RecordAuthors>, HDT_RecordWithMainText> keyWorkIndex = HashMultimap.create();
  private final BidiOneToManyMap<HDT_RecordWithMainText, MainText> displayedAtIndex = new BidiOneToManyMap<>();  // key=displayed, value=displayers
  private final Map<String, HDT_Work> bibEntryKeyToWork = new HashMap<>();
  private final List<HDT_Record> initialNavList = new ArrayList<>();
  private final EnumMap<RecordType, RelationChangeHandler> keyWorkHandlers = new EnumMap<>(RecordType.class);

  public Preferences prefs = null;
  private LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection> bibLibrary = null;

  private Instant dbCreationDate;
  protected String dbID = "";

  // Whether FTS is enabled for the loaded database on this computer. Decided once at load time from
  // app.prefs and cached, so toggling the setting mid-session takes effect only on the next load.
  private boolean ftsEnabledForCurDB = true;

  protected DialogResult deleteFileAnswer;

  protected RegistryAccessor registryAccessor;
  protected FilePath rootFilePath;
  private FilePath hdbFilePath;

  private DBState state = DBState.CLOSED;

  private boolean resolveAgain = false, pointerResolutionInProgress     = false, deletionInProgress = false,
                  initialized  = false, startMentionsRebuildAfterDelete = false;

  /**
   * For each kind of data that the next save will write in a newer format, named as {@link #checkVersion}
   * names it, the newest version of Hypernomicon that will no longer be able to load it. Filled while
   * loading, on the load task's thread for the record files, and reported once the load is done by
   * {@link #showUpgradeWarning()}.
   */
  private final Map<String, VersionNumber> upgradeWarnings = new LinkedHashMap<>();

  public boolean runningConversion            = false,  // suppresses "modified date" updating
                 recordDeletionTestInProgress = false,  // suppresses file deletion prompts and mentions index building
                 folderDeletionBypassEnabled  = true;   // skip resolvePointers/cleanupRelations for folder deletions; should be true unless testing

//---------------------------------------------------------------------------
  @FunctionalInterface public interface RelationChangeHandler { void handle(HDT_Record subject, HDT_Record object, boolean affirm); }
//---------------------------------------------------------------------------

  public boolean isDeletionInProgress()                              { return deletionInProgress; }
  public boolean resolvingPointers()                                 { return pointerResolutionInProgress; }
  public int getNextID(RecordType type)                              { return datasets.get(type).getNextID(); }
  public boolean idAvailable(RecordType type, int id)                { return datasets.get(type).idAvailable(id); }
  public boolean idFreedSinceSave(RecordType type, int id)           { return datasets.get(type).idFreedSinceSave(id); }
  public Tag mainTextTagForRecordType(RecordType type)               { return nullSwitch(datasets.get(type), null, HyperDataset::getMainTextTag); }
  public long totalRecordCount()                                     { return accessors.values().stream().mapToLong(Collection::size).sum(); }
  public Stream<HDT_Record> allRecords()                             { return accessors.values().stream().flatMap(Collection::stream); }
  public boolean bibLibraryIsLinked()                                { return bibLibrary != null; }
  public String bibLibraryUserFriendlyName()                         { return bibLibraryIsLinked() ? bibLibrary.getUserFriendlyName() : ""; }
  public void setBibChecksum(String checksum)                        { xmlChecksums.put(BIB_FILE_NAME, checksum); }
  public Instant getCreationDate()                                   { return dbCreationDate; }
  public String getDBID()                                            { return dbID; }
  public RecordType getSubjType(RelationType relType)                { return relationSets.get(relType).getSubjType(); }
  public RecordType getObjType(RelationType relType)                 { return relationSets.get(relType).getObjType(); }
  public boolean relationIsMulti(RelationType relType)               { return relTypeToIsMulti.get(relType); }
  public List<HDT_Record> initialNavHistory()                        { return Collections.unmodifiableList(initialNavList); }
  public String getSearchKey(HDT_Record record)                      { return searchKeys.getStringForRecord(record); }
  public Keyword getKeyByKeyword(String keyword)                     { return searchKeys.getKeywordObjByKeywordStr(keyword); }
  public String firstActiveKeyWord(HDT_Record record)                { return searchKeys.firstActiveKeyword(record); }
  public Iterable<Keyword> getKeywordsByPrefix(String prefix)        { return searchKeys.getKeywordsByPrefix(prefix); }
  public Iterable<KeywordBinding> getKeysByRecord(HDT_Record record) { return searchKeys.getKeysByRecord(record); }
  public HDT_Work getWorkByBibEntryKey(String key)                   { return bibEntryKeyToWork.get(key); }
  public boolean reindexingMentioners()                              { return mentionsIndex.isRebuilding(); }

  /**
   * The linked reference manager entry with the given key, or null if there is none, including
   * when no library is linked: a work can be asked for its entry while the database is loading,
   * before the library is linked.
   */
  public BibEntry<?, ?> getBibEntryByKey(String key)                 { return bibLibrary == null ? null : bibLibrary.getEntryByKey(key); }

  /**
   * Whether full-text search is enabled for the currently-loaded database on this computer.
   * Controlled per (database, machine) by a checkbox on the FTS settings page; the flag lives in
   * the per-machine {@code app.prefs} under {@link PrefKey#FTS_DISABLED_DBS}, keyed by dbID. The
   * value is decided once when the database is loaded and cached for the session, so toggling the
   * setting takes effect only on the next load (matching the FTS settings page's notice).
   */
  public boolean ftsEnabledOnThisComputer() { return ftsEnabledForCurDB; }

  public void setSearchKey(HDT_Record record, String newKey, boolean noMod, boolean rebuildMentions, boolean confirmDup) throws DuplicateSearchKeyException, SearchKeyTooShortException
  { searchKeys.setSearchKey(record, newKey, noMod, rebuildMentions, confirmDup); }

  public LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection> getBibLibrary()  { return bibLibrary; }

  public void addRelationChangeHandler(RelationType relType, RelationChangeHandler handler) { relationSets.get(relType).addChangeHandler(handler); }
  public void addKeyWorkHandler(RecordType recordType, RelationChangeHandler handler)       { keyWorkHandlers.put(recordType, handler); }
  public void addCloseDBHandler(Runnable handler)                                           { dbCloseHandlers.add(handler); }
  public void addPreDBChangeHandler(Runnable handler)                                       { dbPreChangeHandlers.add(handler); }
  public void addDBLoadedHandler(Runnable handler)                                          { dbLoadedHandlers.add(handler); }
  public void addMentionsNdxCompleteHandler(Runnable handler)                               { dbMentionsNdxCompleteHandlers.add(handler); }
  public void addBibChangedHandler(Runnable handler)                                        { bibChangedHandlers.add(handler); }
  public void addChangeRecordIDHandler(ChangeRecordIDHandler handler)                       { changeRecordIDHandlers.add(handler); }
  public boolean hasRecordDeleteHandlers()                                                  { return recordDeleteHandlers.isEmpty() == false; }
  public Stream<Consumer<HDT_Record>> getRecordDeleteHandlers()                             { return recordDeleteHandlers.stream(); }
  public boolean hasRecordModifyHandlers()                                                  { return recordModifyHandlers.isEmpty() == false; }
  public Stream<Consumer<HDT_Record>> getRecordModifyHandlers()                             { return recordModifyHandlers.stream(); }

  /**
   * Register a handler that runs when a record is deleted. Handlers are invoked on
   * the FX application thread via {@code runInFXThread}. By the time the handler runs,
   * the record may already be expired (ID set to -1, items expired). Do not rely on
   * the record's ID or data; use it only for identity comparisons and UI cleanup.
   */
  public void addDeleteHandler(Consumer<HDT_Record> handler)                                { recordDeleteHandlers.add(handler); }

  /**
   * Unregister a handler added with {@link #addDeleteHandler}. Only unit tests do this; the application
   * keeps its delete handlers for the whole session.
   */
  void removeDeleteHandlerForTesting(Consumer<HDT_Record> handler)                          { assertThatThisIsUnitTestThread(); recordDeleteHandlers.remove(handler); }

  /**
   * Register a handler that runs each time a record is modified ({@link HDT_Record#modifyNow})
   * while the database is online. Unlike delete handlers, these run synchronously on the thread
   * making the change, often while {@code globalLock} is held (the relation lists and pointers call
   * {@code modifyNow} before releasing it), and many times over: several times for one edit, and in
   * bulk during imports and syncs. A handler must therefore be cheap and thread-safe, and must not
   * call back into the database; the usual one just notes that something changed, for the UI to
   * act on later.
   */
  public void addModifyHandler(Consumer<HDT_Record> handler)                                { recordModifyHandlers.add(handler); }

  public boolean isOnline () { return state == DBState.ONLINE; }
  public boolean isOffline() { return state != DBState.ONLINE; }
  public boolean isLoaded () { return (state == DBState.LOADED_BUT_OFFLINE) || (state == DBState.ONLINE); }
  public boolean isLoading() { return state == DBState.LOADING; }

  public DBState getState () { return state; }

  /**
   * This updates the displayedAt index when the MainText object for a record is being replaced:
   * the new object takes the old one's place on the displayer side. The displayed side is keyed
   * by record, so it needs no update. This does not assume that the record's MainText reference
   * has been changed yet, and does not change the record's MainText reference; the caller usually
   * does that right after calling this function.
   * @param oldMT The previous MainText object the record was pointing to
   * @param newMT The new MainText object the record will be pointing to
   */
  public void replaceMainText(MainText oldMT, MainText newMT) { displayedAtIndex.replaceValue(oldMT, newMT); }

  /**
   * Takes a MainText object out of the displayer side of the displayedAt index, once its record
   * has been deleted.
   * @param displayer The deleted record's MainText object
   */
  public void removeDisplayer(MainText displayer)             { displayedAtIndex.removeReverseKey(displayer); }

  public void rebuildMentions()                               { rebuildMentions(""); }
  public void rebuildMentions(String logFileName)             { if (isOnline() && (recordDeletionTestInProgress == false)) mentionsIndex.startRebuild(logFileName); }
  public void updateMentioner(HDT_Record record)              { if (isOnline()) mentionsIndex.updateMentioner(record); }
  public boolean waitUntilRebuildIsDone()                     { return mentionsIndex.waitUntilRebuildIsDone(); }

  public boolean firstMentionsSecond(HDT_Record mentioner, HDT_Record target, boolean descOnly, MutableBoolean choseNotToWait) {
    return mentionsIndex.firstMentionsSecond(mentioner, target, descOnly, choseNotToWait); }
  public Set<HDT_Record> getMentionerSet(HDT_Record target, boolean descOnly, MutableBoolean choseNotToWait) {
    return mentionsIndex.getMentionerSet(target, descOnly, choseNotToWait); }
  public Set<HDT_Record> getMentionerSet(HDT_Record target, boolean descOnly) {
    return mentionsIndex.getMentionerSet(target, descOnly); }

//---------------------------------------------------------------------------

  public String     getNestedString (HDT_Record subj, HDT_Record obj, Tag tag) { return relSet(subj, obj).getNestedString (subj, obj, tag); }
  public boolean    getNestedBoolean(HDT_Record subj, HDT_Record obj, Tag tag) { return relSet(subj, obj).getNestedBoolean(subj, obj, tag); }
  public Ternary    getNestedTernary(HDT_Record subj, HDT_Record obj, Tag tag) { return relSet(subj, obj).getNestedTernary(subj, obj, tag); }
  public HDT_Record getNestedPointer(HDT_Record subj, HDT_Record obj, Tag tag) { return relSet(subj, obj).getNestedPointer(subj, obj, tag); }
  public boolean    relationHasNestedValues(RelationType relType)              { return relationSets.get(relType).getHasNestedItems(); }
  public HDI_Schema getNestedSchema(RelationType relType, Tag tag)             { return relationSets.get(relType).getSchema(tag); }
  public Set<Tag>   getNestedTags(RelationType relType)                        { return relationSets.get(relType).getNestedTags(); }

  @SuppressWarnings("unchecked")
  private <HDT_SubjType extends HDT_Record, HDT_ObjType extends HDT_Record> RelationSet<HDT_SubjType, HDT_ObjType> relSet(HDT_SubjType subj, HDT_ObjType obj)
  { return (RelationSet<HDT_SubjType, HDT_ObjType>) relationSets.get(getRelation(subj.getType(), obj.getType(), false)); }

  @SuppressWarnings("unchecked")
  private <HDT_SubjType extends HDT_Record, HDT_ObjType extends HDT_Record> RelationSet<HDT_SubjType, HDT_ObjType> relSet(RelationType relType)
  { return (RelationSet<HDT_SubjType, HDT_ObjType>) relationSets.get(relType); }

  public void setNestedItemFromOfflineValue(HDT_Record subj, HDT_Record obj, Tag tag, HDI_OfflineBase value) throws RelationCycleException, HDB_InternalError
  { relSet(subj, obj).setNestedItemFromOfflineValue(subj, obj, tag, value); }

  public void saveNestedValuesToOfflineMap(HDT_Record subj, HDT_Record obj, Map<Tag, HDI_OfflineBase> tagToNestedItem, RecordState recordState)
  { relSet(subj, obj).saveNestedValuesToOfflineMap(subj, obj, tagToNestedItem, recordState); }

  public <HDT_ObjType extends HDT_Record, HDT_SubjType extends HDT_Record> HyperObjList<HDT_SubjType, HDT_ObjType> getObjectList(RelationType relType, HDT_SubjType subj, boolean modTracking)
  { return new HyperObjList<>(relSet(relType), subj, modTracking); }

  public <HDT_ObjType extends HDT_Record, HDT_SubjType extends HDT_Record> HyperSubjList<HDT_SubjType, HDT_ObjType> getSubjectList(RelationType relType, HDT_ObjType obj)
  { return new HyperSubjList<>(relSet(relType), obj); }

  public <HDT_ObjType extends HDT_Record, HDT_SubjType extends HDT_Record> HyperObjPointer<HDT_SubjType, HDT_ObjType> getObjPointer(RelationType relType, HDT_SubjType subj)
  { return new HyperObjPointer<>(relSet(relType), subj, true); }

  public <HDT_ObjType extends HDT_Record, HDT_SubjType extends HDT_Record> HyperSubjPointer<HDT_SubjType, HDT_ObjType> getSubjPointer(RelationType relType, HDT_ObjType obj)
  { return new HyperSubjPointer<>(relSet(relType), obj); }

  @SuppressWarnings("unchecked")
  public <HDT_SubjType extends HDT_Record, HDT_ObjType extends HDT_Record> List<ObjectGroup> getObjectGroupList(RelationType relType, HDT_SubjType subj, Collection<Tag> tags)
  { return ((RelationSet<HDT_SubjType, HDT_ObjType>)relationSets.get(relType)).getObjectGroupList(subj, tags); }

  @SuppressWarnings("unchecked")
  public <HDT_SubjType extends HDT_Record, HDT_ObjType extends HDT_Record> void updateObjectGroups(RelationType relType, HDT_SubjType subj, List<ObjectGroup> groups) throws RelationCycleException
  { ((RelationSet<HDT_SubjType, HDT_ObjType>)relationSets.get(relType)).updateObjectGroups(subj, groups); subj.modifyNow(); }

  public void updateNestedString(HDT_Record subj, HDT_Record obj, Tag tag, String str)
  { if (relSet(subj, obj).setNestedString(subj, obj, tag, str)) subj.modifyNow(); }

  public void updateNestedBoolean(HDT_Record subj, HDT_Record obj, Tag tag, boolean bool)
  { if (relSet(subj, obj).setNestedBoolean(subj, obj, tag, bool)) subj.modifyNow(); }

  public void updateNestedTernary(HDT_Record subj, HDT_Record obj, Tag tag, Ternary ternary)
  { if (relSet(subj, obj).setNestedTernary(subj, obj, tag, ternary)) subj.modifyNow(); }

  public void updateNestedPointer(HDT_Record subj, HDT_Record obj, Tag tag, HDT_Record target)
  { if (relSet(subj, obj).setNestedPointer(subj, obj, tag, target)) subj.modifyNow(); }

  @SuppressWarnings("unchecked")
  public <HDT_SubjType extends HDT_Record, HDT_ObjType extends HDT_Record> void resolvePointersByRelation(RelationType relType, HDT_SubjType subj) throws HDB_InternalError
  { ((RelationSet<HDT_SubjType, HDT_ObjType>) relationSets.get(relType)).resolvePointers(subj); }

  private HDT_Folder xmlFolder, booksFolder, papersFolder, miscFilesFolder, picturesFolder, resultsFolder, unenteredFolder, topicalFolder;

  public HDT_Folder getRootFolder     () { return folders.getByID(ROOT_FOLDER_ID); }
  public HDT_Folder getXmlFolder      () { return xmlFolder      ; }
  public HDT_Folder getBooksFolder    () { return booksFolder    ; }
  public HDT_Folder getPapersFolder   () { return papersFolder   ; }
  public HDT_Folder getMiscFilesFolder() { return miscFilesFolder; }
  public HDT_Folder getPicturesFolder () { return picturesFolder ; }
  public HDT_Folder getResultsFolder  () { return resultsFolder  ; }
  public HDT_Folder getUnenteredFolder() { return unenteredFolder; }
  public HDT_Folder getTopicalFolder  () { return topicalFolder  ; }

  public HDT_Folder getSpecialFolder(String prefKey)
  {
    return switch (prefKey)
    {
      case FolderIDPrefKey.PICTURES   -> picturesFolder;
      case FolderIDPrefKey.BOOKS      -> booksFolder;
      case FolderIDPrefKey.PAPERS     -> papersFolder;
      case FolderIDPrefKey.RESULTS    -> resultsFolder;
      case FolderIDPrefKey.UNENTERED  -> unenteredFolder;
      case FolderIDPrefKey.MISC_FILES -> miscFilesFolder;
      case FolderIDPrefKey.TOPICAL    -> topicalFolder;
      case FolderIDPrefKey.XML        -> xmlFolder;
      default                         -> null;
    };
  }

  public FilePath getHdbPath   () { return hdbFilePath; }
  public FilePath getRootPath  () { return rootFilePath; }
  public FilePath xmlPath      () { return rootFilePath.resolve(DEFAULT_XML_PATH); }

  public FilePath booksPath    () { return booksFolder    .filePath(); }
  public FilePath papersPath   () { return papersFolder   .filePath(); }
  public FilePath miscFilesPath() { return miscFilesFolder.filePath(); }
  public FilePath picturesPath () { return picturesFolder .filePath(); }
  public FilePath resultsPath  () { return resultsFolder  .filePath(); }
  public FilePath unenteredPath() { return unenteredFolder.filePath(); }
  public FilePath topicalPath  () { return topicalFolder  .filePath(); }

  public FilePath getRootPath  (String fileNameStr) { return rootFilePath.resolve(fileNameStr); }
  public FilePath xmlPath      (String fileNameStr) { return rootFilePath.resolve(DEFAULT_XML_PATH, fileNameStr); }

  public FilePath booksPath    (String fileNameStr) { return booksFolder    .filePath().resolve(fileNameStr); }
  public FilePath papersPath   (String fileNameStr) { return papersFolder   .filePath().resolve(fileNameStr); }
  public FilePath miscFilesPath(String fileNameStr) { return miscFilesFolder.filePath().resolve(fileNameStr); }
  public FilePath picturesPath (String fileNameStr) { return picturesFolder .filePath().resolve(fileNameStr); }
  public FilePath resultsPath  (String fileNameStr) { return resultsFolder  .filePath().resolve(fileNameStr); }
  public FilePath unenteredPath(String fileNameStr) { return unenteredFolder.filePath().resolve(fileNameStr); }
  public FilePath topicalPath  (String fileNameStr) { return topicalFolder  .filePath().resolve(fileNameStr); }

//---------------------------------------------------------------------------

  public final DatasetAccessor<HDT_Person         > persons;
  public final DatasetAccessor<HDT_PersonStatus   > personStatuses;
  public final DatasetAccessor<HDT_Institution    > institutions;
  public final DatasetAccessor<HDT_InstitutionType> institutionTypes;
  public final DatasetAccessor<HDT_Region         > regions;
  public final DatasetAccessor<HDT_Country        > countries;
  public final DatasetAccessor<HDT_Rank           > ranks;
  public final DatasetAccessor<HDT_Investigation  > investigations;
  public final DatasetAccessor<HDT_Debate         > debates;
  public final DatasetAccessor<HDT_Argument       > arguments;
  public final DatasetAccessor<HDT_Position       > positions;
  public final DatasetAccessor<HDT_Field          > fields;
  public final DatasetAccessor<HDT_Subfield       > subfields;
  public final DatasetAccessor<HDT_Term           > terms;
  public final DatasetAccessor<HDT_Concept        > concepts;
  public final DatasetAccessor<HDT_ConceptSense   > conceptSenses;
  public final DatasetAccessor<HDT_Work           > works;
  public final DatasetAccessor<HDT_WorkType       > workTypes;
  public final DatasetAccessor<HDT_WorkLabel      > workLabels;
  public final DatasetAccessor<HDT_PositionVerdict> positionVerdicts;
  public final DatasetAccessor<HDT_ArgumentVerdict> argumentVerdicts;
  public final DatasetAccessor<HDT_MiscFile       > miscFiles;
  public final DatasetAccessor<HDT_WorkFile       > workFiles;
  public final DatasetAccessor<HDT_Folder         > folders;
  public final DatasetAccessor<HDT_Note           > notes;
  public final DatasetAccessor<HDT_Glossary       > glossaries;
  public final DatasetAccessor<HDT_Hub            > hubs;
  public final DatasetAccessor<HDT_PersonGroup    > personGroups;
  public final DatasetAccessor<HDT_FileType       > fileTypes;

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected AbstractHyperDB()
  {
    persons          = getAccessor(HDT_Person         .class);
    personStatuses   = getAccessor(HDT_PersonStatus   .class);
    institutions     = getAccessor(HDT_Institution    .class);
    institutionTypes = getAccessor(HDT_InstitutionType.class);
    regions          = getAccessor(HDT_Region         .class);
    countries        = getAccessor(HDT_Country        .class);
    ranks            = getAccessor(HDT_Rank           .class);
    investigations   = getAccessor(HDT_Investigation  .class);
    debates          = getAccessor(HDT_Debate         .class);
    arguments        = getAccessor(HDT_Argument       .class);
    terms            = getAccessor(HDT_Term           .class);
    concepts         = getAccessor(HDT_Concept        .class);
    conceptSenses    = getAccessor(HDT_ConceptSense   .class);
    works            = getAccessor(HDT_Work           .class);
    workTypes        = getAccessor(HDT_WorkType       .class);
    workLabels       = getAccessor(HDT_WorkLabel      .class);
    fields           = getAccessor(HDT_Field          .class);
    subfields        = getAccessor(HDT_Subfield       .class);
    positions        = getAccessor(HDT_Position       .class);
    positionVerdicts = getAccessor(HDT_PositionVerdict.class);
    argumentVerdicts = getAccessor(HDT_ArgumentVerdict.class);
    miscFiles        = getAccessor(HDT_MiscFile       .class);
    workFiles        = getAccessor(HDT_WorkFile       .class);
    folders          = getAccessor(HDT_Folder         .class);
    notes            = getAccessor(HDT_Note           .class);
    glossaries       = getAccessor(HDT_Glossary       .class);
    hubs             = getAccessor(HDT_Hub            .class);
    personGroups     = getAccessor(HDT_PersonGroup    .class);
    fileTypes        = getAccessor(HDT_FileType       .class);

    RelationSet.init(relationSets);

  /* ************************************************************************* *
  * ************************************************************************** *
  * *                                                                        * *
  * *                        Record Type Definitions                         * *
  * *                                                                        * *
  * ************************************************************************** *
  * ************************************************************************** */

    // Nested items are defined in RelationSet.createSet()

    addStringItem  (hdtArgument                      , tagName);
    addTernaryItem (hdtArgument                      , tagIsArgument);
    addPointerMulti(hdtArgument, rtWorkOfArgument    , tagWork);
    addPointerMulti(hdtArgument, rtPositionOfArgument, tagPosition);
    addPointerMulti(hdtArgument, rtTargetArgOfArg    , tagTargetArgument);
    addMainTextItem(hdtArgument                      , tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem  (hdtDebate                        , tagName);
    addPointerMulti(hdtDebate, rtParentDebateOfDebate, tagLargerDebate);
    addPointerMulti(hdtDebate, rtParentPosOfDebate   , tagLargerPosition);
    addMainTextItem(hdtDebate                        , tagHub, tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem   (hdtMiscFile                    , tagName);
    addPointerSingle(hdtMiscFile, rtTypeOfFile      , tagFileType);
    addPointerSingle(hdtMiscFile, rtWorkOfMiscFile  , tagWork);
    addPathItem     (hdtMiscFile, rtFolderOfMiscFile, tagFolder, tagFileName);
    addAuthorsItem  (hdtMiscFile, rtAuthorOfFile);
    addBooleanItem  (hdtMiscFile                    , tagAnnotated);
    addMainTextItem (hdtMiscFile                    , tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem (hdtWorkFile                    , tagName);
    addPathItem   (hdtWorkFile, rtFolderOfWorkFile, tagFolder, tagFileName);
    addBooleanItem(hdtWorkFile                    , tagAnnotated);

    addStringItem(hdtFolder                        , tagName);
    addPathItem  (hdtFolder, rtParentFolderOfFolder, tagParentFolder, tagFileName);

    addStringItem   (hdtInstitution                    , tagName);
    addPointerSingle(hdtInstitution, rtTypeOfInst      , tagInstitutionType);
    addPointerSingle(hdtInstitution, rtParentInstOfInst, tagParentInst);
    addPointerSingle(hdtInstitution, rtRegionOfInst    , tagRegion);
    addPointerSingle(hdtInstitution, rtCountryOfInst   , tagCountry);
    addStringItem   (hdtInstitution                    , tagWebURL);
    addStringItem   (hdtInstitution                    , tagCity);

    addStringItem   (hdtInvestigation               , tagName);
    addPointerSingle(hdtInvestigation, rtPersonOfInv, tagPerson);
    addMainTextItem (hdtInvestigation               , tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem   (hdtNote                    , tagName);
    addPointerMulti (hdtNote, rtParentNoteOfNote, tagParentNote);
    addPointerSingle(hdtNote, rtFolderOfNote    , tagFolder);
    addMainTextItem (hdtNote                    , tagHub, tagText, tagDisplayRecord, tagKeyWork);

    addPersonNameItem();
    addPointerSingle (hdtPerson, rtStatusOfPerson       , tagPersonStatus);
    addPointerMulti  (hdtPerson, rtInstOfPerson         , tagInstitution);
    addPointerSingle (hdtPerson, rtRankOfPerson         , tagRank);
    addPointerSingle (hdtPerson, rtFieldOfPerson        , tagField);
    addPointerSingle (hdtPerson, rtSubfieldOfPerson     , tagSubfield);
    addStringItem    (hdtPerson                         , tagWebURL);
    addStringItem    (hdtPerson                         , tagORCID);
    addPathItem      (hdtPerson, rtPictureFolderOfPerson, tagPictureFolder, tagPicture);
    addStringItem    (hdtPerson                         , tagPictureCrop);
    addMainTextItem  (hdtPerson                         , tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem  (hdtPersonGroup                      , tagName);
    addPointerMulti(hdtPersonGroup, rtParentGroupOfGroup, tagParentGroup);

    addStringItem  (hdtPosition                     , tagName);
    addPointerMulti(hdtPosition, rtParentDebateOfPos, tagDebate);
    addPointerMulti(hdtPosition, rtParentPosOfPos   , tagLargerPosition);
    addMainTextItem(hdtPosition                     , tagHub, tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem   (hdtRegion                   , tagName);
    addStringItem   (hdtRegion                   , tagAbbreviation);
    addPointerSingle(hdtRegion, rtCountryOfRegion, tagCountry);

    addStringItem   (hdtSubfield                   , tagName);
    addPointerSingle(hdtSubfield, rtFieldOfSubfield, tagField);

    addStringItem (hdtPositionVerdict, tagName);
    addStringItem (hdtPositionVerdict, tagShortName);
    addTernaryItem(hdtPositionVerdict, tagInFavor);

    addStringItem (hdtArgumentVerdict, tagName);
    addStringItem (hdtArgumentVerdict, tagShortName);
    addTernaryItem(hdtArgumentVerdict, tagInFavor);

    addStringItem  (hdtTerm                 , tagTerm);
    addPointerMulti(hdtTerm, rtConceptOfTerm, tagConcept);

    addStringItem   (hdtConcept                          , tagName);
    addPointerSingle(hdtConcept, rtGlossaryOfConcept     , tagGlossary);
    addPointerSingle(hdtConcept, rtSenseOfConcept        , tagSense);
    addPointerMulti (hdtConcept, rtParentConceptOfConcept, tagParentConcept);
    addMainTextItem (hdtConcept                          , tagHub, tagDefinition, tagDisplayRecord, tagKeyWork);

    addStringItem  (hdtGlossary                            , tagName);
    addBooleanItem (hdtGlossary                            , tagActive);
    addPointerMulti(hdtGlossary, rtParentGlossaryOfGlossary, tagParentGlossary);

    addStringItem     (hdtWork                    , tagTitle);
    addPointerSingle  (hdtWork, rtTypeOfWork      , tagWorkType);
    addPointerSingle  (hdtWork, rtParentWorkOfWork, tagLargerWork);
    addPointerMulti   (hdtWork, rtWorkFileOfWork  , tagWorkFile);
    addAuthorsItem    (hdtWork, rtAuthorOfWork);
    addStringItem     (hdtWork                    , tagWebURL);
    addStringItem     (hdtWork                    , tagStartPageNum);  // These are only used for works with an external file path. Otherwise, nested page
    addStringItem     (hdtWork                    , tagEndPageNum);    // number items in rtWorkFileOfWork relation are used.
    addBibDateItem    (hdtWork                    , tagBibDate);
    addBibEntryKeyItem();
    addStringItem     (hdtWork                    , tagMiscBib);
    addStringItem     (hdtWork                    , tagDOI);
    addStringItem     (hdtWork                    , tagISBN);
    addMainTextItem   (hdtWork                    , tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem  (hdtWorkLabel                      , tagText);
    addPointerMulti(hdtWorkLabel, rtParentLabelOfLabel, tagParentLabel);
    addMainTextItem(hdtWorkLabel                      , tagHub, tagDescription, tagDisplayRecord, tagKeyWork);

    addStringItem   (hdtHub, tagName);
    addHubSpokesItem();
    addMainTextItem (hdtHub, tagDescription, tagDisplayRecord, tagKeyWork);

    initialized = true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public DatasetAccessor<? extends HDT_Record> records(RecordType type)
  {
    DatasetAccessor<? extends HDT_Record> accessor = accessors.get(type);

    if (accessor == null) throw new NoSuchElementException("Internal error: null dataset");

    return accessor;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean creatingDataset = false, startingDBSession = false;

  public static boolean isCreatingDataset  () { return creatingDataset; }
  public static boolean isStartingDBSession() { return startingDBSession; }

  private <HDT_T extends HDT_Record> DatasetAccessor<HDT_T> getAccessor(Class<HDT_T> klass)
  {
    RecordType type = typeByRecordClass(klass);

    creatingDataset = true;
    HyperDataset<HDT_T> dataset = HyperDataset.create(type);
    creatingDataset = false;

    DatasetAccessor<HDT_T> accessor = dataset.getAccessor();
    datasets.put(type, dataset);
    accessors.put(type, accessor);

    return accessor;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void addItem(RecordType recordType, HyperDataCategory dataCat, RelationType relType, Tag... tags)
  {
    EnumSet<RecordType> types = tagToSubjType.get(tags[0]);

    if (types == null)
    {
      types = EnumSet.noneOf(RecordType.class);

      for (Tag tag : tags)
        tagToSubjType.put(tag, types);
    }

    HDI_Schema schema;

    if (types.contains(recordType))
    {
      schema = datasets.get(recordType).getSchema(tags[0]);
      assert(schema.category() == dataCat);
    }
    else
    {
      switch (dataCat)
      {
        case hdcPointerMulti : case hdcPointerSingle : case hdcPath : case hdcAuthors :

          schema = new HDI_Schema(dataCat, relType, tags);

          if (relType != rtNone)
            relTypeToIsMulti.put(relType, (dataCat == hdcPointerMulti) || (dataCat == hdcAuthors));

          break;

        default : schema = new HDI_Schema(dataCat, tags); break;
      }

      types.add(recordType);
      datasets.get(recordType).addSchema(schema);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void addTernaryItem  (RecordType type,                  Tag... tags) { addItem(type, hdcTernary       , rtNone, tags); }
  private void addBooleanItem  (RecordType type,                  Tag... tags) { addItem(type, hdcBoolean       , rtNone, tags); }
  private void addPointerMulti (RecordType type, RelationType rt, Tag... tags) { addItem(type, hdcPointerMulti  , rt    , tags); }
  private void addPointerSingle(RecordType type, RelationType rt, Tag... tags) { addItem(type, hdcPointerSingle , rt    , tags); }
  private void addStringItem   (RecordType type,                  Tag... tags) { addItem(type, hdcString        , rtNone, tags); }
  private void addBibDateItem  (RecordType type,                  Tag... tags) { addItem(type, hdcBibDate       , rtNone, tags); }
  private void addPathItem     (RecordType type, RelationType rt, Tag... tags) { addItem(type, hdcPath          , rt    , tags); }
  private void addMainTextItem (RecordType type,                  Tag... tags) { addItem(type, hdcMainTextAndHub, rtNone, tags); }
  private void addAuthorsItem  (RecordType type, RelationType rt             ) { addItem(type, hdcAuthors       , rt    , tagAuthor); }

  private void addBibEntryKeyItem() { addItem(hdtWork,   hdcBibEntryKey, rtNone, tagBibEntryKey           ); }

  private void addPersonNameItem () { addItem(hdtPerson, hdcPersonName,  rtNone, tagFirstName, tagLastName); }
  private void addHubSpokesItem  () { addItem(hdtHub,    hdcHubSpokes,   rtNone, tagSpokeRecord           ); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings({ "unused", "unchecked" })
  private <HDT_T extends HDT_Record> Set<HDT_T> getOrphans(RelationType relType, Class<HDT_T> klazz)
  {
    return (Set<HDT_T>) relationSets.get(relType).getOrphans();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void attachOrphansToRoots()
  {
    Set<HDT_Position> posOrphans = getOrphans(rtParentPosOfPos, HDT_Position.class);

    getOrphans(rtParentDebateOfPos, HDT_Position.class).stream().filter(posOrphans::contains)
                                                       .forEach(position -> position.largerDebates.add(debates.getByID(1)));

    Set<HDT_Debate> debateOrphans = getOrphans(rtParentDebateOfDebate, HDT_Debate.class);

    getOrphans(rtParentPosOfDebate, HDT_Debate.class).stream().filter(debateOrphans::contains)
                                                     .forEach(debate -> debate.largerDebates.add(debates.getByID(1)));

    getOrphans(rtParentNoteOfNote        , HDT_Note       .class).forEach(note     -> note    .parentNotes     .add(notes       .getByID(1)));
    getOrphans(rtParentLabelOfLabel      , HDT_WorkLabel  .class).forEach(label    -> label   .parentLabels    .add(workLabels  .getByID(1)));
    getOrphans(rtParentGroupOfGroup      , HDT_PersonGroup.class).forEach(group    -> group   .parentGroups    .add(personGroups.getByID(1)));
    getOrphans(rtParentGlossaryOfGlossary, HDT_Glossary   .class).forEach(glossary -> glossary.parentGlossaries.add(glossaries  .getByID(1)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void cleanupRelations() throws HDB_InternalError
  {
    globalLock.lock();

    try
    {
      for (RelationSet<? extends HDT_Record, ? extends HDT_Record> relationSet : relationSets.values())
        relationSet.cleanup();
    }
    finally
    {
      globalLock.unlock();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public abstract void fileNoLongerInUse(FilePath filePath);

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The records XML files as a save writes them, built by {@link #buildRecordsXML}, and the state
   * each record was written in, which becomes its saved copy at {@link #commitSavedCopies}.
   */
  record RecordsXML(List<String> fileNames, List<StringBuilder> contents, Map<HDT_Record, RecordState> writtenStates) { }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void finalizeXMLFile(RecordsXML recordsXML, String fileName)
  {
    recordsXML.contents().getLast().append(System.lineSeparator()).append("</records>");
    recordsXML.fileNames().add(fileName);
    recordsXML.contents().add(new StringBuilder());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void writeDatasetToXML(RecordsXML recordsXML, HyperTask task, RecordType type) throws HDB_InternalError, CancelledTaskException
  {
    StringBuilder xml = recordsXML.contents().getLast();

    if (xml.isEmpty())
    {
      xml.append("<?xml version=\"1.0\" encoding=\"").append(XML_FILES_CHARSET.name()).append("\"?>").append(System.lineSeparator()).append(System.lineSeparator())
         .append("<records version=\"").append(getVersionNumberSavingAs(appVersionToMaxRecordsXMLVersion)).append("\" xmlns=\"org.hypernomicon\"")

      //   .append(" xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\" xsi:schemaLocation=\"org.hypernomicon http://hypernomicon.org/records.xsd\"")

         .append('>').append(System.lineSeparator()).append(System.lineSeparator());
    }

    datasets.get(type).writeToXML(xml, task, recordsXML.writtenStates());

    if (task != null)
      task.completedCount += records(type).stream().filter(record -> isUnstoredRecord(record) == false).count();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds the text of every records XML file, as a save writes them. No record is changed: the
   * records' saved copies stay as they were until {@link #commitSavedCopies}.
   * @param task the save task, for progress and cancellation; may be null
   */
  RecordsXML buildRecordsXML(HyperTask task) throws HDB_InternalError, CancelledTaskException
  {
    RecordsXML xml = new RecordsXML(new ArrayList<>(), Lists.newArrayList(new StringBuilder()), new IdentityHashMap<>());

    writeDatasetToXML(xml, task, hdtPersonStatus);    writeDatasetToXML(xml, task, hdtRank);            writeDatasetToXML(xml, task, hdtField);
    writeDatasetToXML(xml, task, hdtSubfield);        writeDatasetToXML(xml, task, hdtWorkType);        writeDatasetToXML(xml, task, hdtFileType);
    writeDatasetToXML(xml, task, hdtCountry);         writeDatasetToXML(xml, task, hdtRegion);          writeDatasetToXML(xml, task, hdtPositionVerdict);
    writeDatasetToXML(xml, task, hdtArgumentVerdict); writeDatasetToXML(xml, task, hdtInstitutionType); writeDatasetToXML(xml, task, hdtPersonGroup);

                                                      finalizeXMLFile(xml, OTHER_FILE_NAME);

    writeDatasetToXML(xml, task, hdtPerson);          finalizeXMLFile(xml, PERSON_FILE_NAME);
    writeDatasetToXML(xml, task, hdtInstitution);     finalizeXMLFile(xml, INSTITUTION_FILE_NAME);
    writeDatasetToXML(xml, task, hdtInvestigation);   finalizeXMLFile(xml, INVESTIGATION_FILE_NAME);
    writeDatasetToXML(xml, task, hdtDebate);          finalizeXMLFile(xml, DEBATE_FILE_NAME);
    writeDatasetToXML(xml, task, hdtArgument);        finalizeXMLFile(xml, ARGUMENT_FILE_NAME);
    writeDatasetToXML(xml, task, hdtPosition);        finalizeXMLFile(xml, POSITION_FILE_NAME);
    writeDatasetToXML(xml, task, hdtGlossary);
    writeDatasetToXML(xml, task, hdtConceptSense);
    writeDatasetToXML(xml, task, hdtTerm);
    writeDatasetToXML(xml, task, hdtConcept);         finalizeXMLFile(xml, TERM_FILE_NAME);
    writeDatasetToXML(xml, task, hdtFolder);
    writeDatasetToXML(xml, task, hdtMiscFile);
    writeDatasetToXML(xml, task, hdtWorkFile);        finalizeXMLFile(xml, FILE_FILE_NAME);
    writeDatasetToXML(xml, task, hdtWorkLabel);
    writeDatasetToXML(xml, task, hdtWork);            finalizeXMLFile(xml, WORK_FILE_NAME);
    writeDatasetToXML(xml, task, hdtNote);            finalizeXMLFile(xml, NOTE_FILE_NAME);
    writeDatasetToXML(xml, task, hdtHub);             finalizeXMLFile(xml, HUB_FILE_NAME);

    return xml;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Makes the states that {@link #buildRecordsXML} wrote the records' saved copies (what "Revert to
   * XML version" restores), and makes the IDs freed since the last save available again. A save
   * calls this once it can no longer be cancelled. Both happen together, for every dataset, because
   * a saved copy taken before a deletion or an ID change can name the ID that was freed; only once
   * every saved copy is replaced can a new record take that ID without a revert pointing at it.
   */
  void commitSavedCopies(RecordsXML recordsXML)
  {
    recordsXML.writtenStates().forEach(HDT_Record::setStoredState);
    datasets.values().forEach(HyperDataset::releaseFreedIDs);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String SAVING_XML_FILES_MESSAGE = "Saving to XML files...";

  public boolean saveAllToPersistentStorage(HyperFavorites favorites)
  {
    if (isLoaded() == false) return false;

    nullSwitch(bibLibrary, LibraryWrapper::stopSyncAndWait);  // The library and its works must not be written while a sync changes them

    if (checkChecksums() == false) return false;

    HyperTask task = new HyperTask("SaveAllToXML", SAVING_XML_FILES_MESSAGE) { @Override protected void call() throws CancelledTaskException, HyperDataException
    {
      totalCount = allRecords().filter(record -> isUnstoredRecord(record) == false).count();

      try
      {
        RecordsXML recordsXML = buildRecordsXML(this);

        // Nothing has been written or changed so far, so the save can still be cancelled. Once the files
        // are being written, a cancel would leave them out of step with one another on disk.

        passPointOfNoReturn();

        commitSavedCopies(recordsXML);

        if (bibLibraryIsLinked())
        {
          updateMessage("Saving bibliographic data...");
          bibLibrary.saveAllToPersistentStorage(this::updateMessage);
          updateMessage(SAVING_XML_FILES_MESSAGE);
        }

        List<String> fileNames = recordsXML.fileNames();

        for (int ndx = 0; ndx < fileNames.size(); ndx++)
          xmlChecksums.put(fileNames.get(ndx), xmlPath(fileNames.get(ndx)).saveCharSequenceAtomically(recordsXML.contents().get(ndx), XML_FILES_CHARSET, this::updateMessage));
      }
      catch (IOException | HDB_InternalError e)
      {
        throw new HyperDataException("An error occurred while saving to XML files. " + getThrowableMessage(e), e);
      }
    }};

    task.setShowDialogImmediately(true);

    if (task.runWithProgressDialog() != State.SUCCEEDED) return false;

    MessageDigest md = newMessageDigest();

    FilePath settingsFinalPath = xmlPath(SETTINGS_FILE_NAME),
             settingsTmpPath   = xmlPath(SETTINGS_FILE_NAME + ".tmp");

    try
    {
      try (OutputStream os = settingsTmpPath.newOutputStreamForcedToDisk();
           DigestOutputStream dos = new DigestOutputStream(os, md))
      {
        favorites.saveToPrefNode();

        prefs.put(PrefKey.SETTINGS_VERSION, getVersionNumberSavingAs(appVersionToMaxSettingsXMLVersion).toString());

        prefs.put(PrefKey.DB_CREATION_DATE, dateTimeToIso8601offset(dbCreationDate));

        prefs.put(PrefKey.DB_ID, dbID);

        prefs.put(PrefKey.INTEGRITY_CHECKSUMS, buildIntegrityManifest());

        prefs.exportSubtree(dos);  // Hardcoded to export in UTF-8
      }

      settingsTmpPath.replaceFileAtomically(settingsFinalPath);
    }
    catch (Exception | AssertionError e)
    {
      // Any failure, not only one to write: the record files have been replaced by now, so whatever went
      // wrong, the temporary file goes and the save stands, with the record data saved. java.util.prefs
      // reports a failure of its XML transformer as an AssertionError.

      logThrowable(e);

      FileDeletion.ofFile(settingsTmpPath).nonInteractiveFailureOK().execute();

      errorPopup("An error occurred while attempting to save database options to " + SETTINGS_FILE_NAME + '.' + System.lineSeparator() +
                 "Record data has been saved to XML files, however." + System.lineSeparator() + getThrowableMessage(e));

      return true;
    }

    xmlChecksums.put(SETTINGS_FILE_NAME, digestHexStr(md));

    try
    {
      saveHdbFile(hdbFilePath);
    }
    catch (IOException e)
    {
      errorPopup("An error occurred while saving " + hdbFilePath.getNameOnly() + ": " + getThrowableMessage(e));
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Writes the {@code .hdb} file with the relative path from the database root
   * to Settings.xml, using the platform's native path separator.
   */
  public static void saveHdbFile(FilePath hdbFilePath) throws IOException
  {
    hdbFilePath.saveCharSequenceAtomically(FilePath.of(DEFAULT_XML_PATH).resolve(SETTINGS_FILE_NAME).toString(), XML_FILES_CHARSET);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds the integrity manifest string from all current checksums except Settings.xml
   * (which cannot validate itself). Format: {@code filename1:hex1;filename2:hex2;...}
   * sorted alphabetically by filename.
   */
  private String buildIntegrityManifest()
  {
    return xmlChecksums.entrySet().stream()
      .filter(entry -> (SETTINGS_FILE_NAME.equals(entry.getKey()) == false))
      .sorted(Map.Entry.comparingByKey())
      .map(entry -> entry.getKey() + ':' + entry.getValue())
      .collect(joining(";"));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Parses an integrity manifest string into a map of filename to expected checksum.
   */
  private static Map<String, String> parseIntegrityManifest(String manifest)
  {
    if (strNullOrBlank(manifest))
      return Map.of();

    Map<String, String> result = new HashMap<>();

    for (String entry : manifest.split(";"))
    {
      int colonNdx = entry.indexOf(':');

      if (colonNdx > 0)
        result.put(entry.substring(0, colonNdx), entry.substring(colonNdx + 1));
    }

    return result;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Removes leftover {@code .tmp} files from the XML directory. These can be
   * left behind if the process crashes during {@link FilePath#saveCharSequenceAtomically}.
   */
  private void cleanupOrphanedTempFiles()
  {
    Set<FilePath> tempFiles = new LinkedHashSet<>();

    try (var stream = Files.newDirectoryStream(xmlPath().toPath(), "*.tmp"))
    {
      for (Path path : stream)
        if (Files.isDirectory(path) == false)
          tempFiles.add(FilePath.of(path));
    }
    catch (IOException e) { return; }  // Best-effort cleanup

    if (tempFiles.isEmpty()) return;

    FileDeletion.ofFiles(tempFiles).nonInteractiveFailureOK().execute();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Compares the integrity manifest saved in Settings.xml against the checksums of the records
   * files computed during load, before the records are brought online, and asks the user whether to
   * go on if any of them is out of sync or if the manifest is missing. The library file is checked
   * later, by {@link #validateLibraryFileChecksum}, because its checksum is known only once the
   * library has been read.
   * @return true if loading should continue, false if the user chose to abort
   */
  private boolean validateRecordsFileChecksums()
  {
    Map<String, String> manifest = parseIntegrityManifest(prefs.get(PrefKey.INTEGRITY_CHECKSUMS, ""));

    if (manifest.isEmpty())
    {
      if (new VersionNumber(prefs.get(PrefKey.SETTINGS_VERSION, "")).compareTo(new VersionNumber(1, 6)) >= 0)
        return confirmDialog("The integrity checksums manifest is missing from " + SETTINGS_FILE_NAME
          + ". Database file integrity cannot be verified.\n\nContinue loading?", "Continue", "Abort", false);

      return true;
    }

    return confirmMismatchedFiles(manifest, fileName -> BIB_FILE_NAME.equals(fileName) == false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Compares the library file's checksum, computed when the library was read, with the integrity
   * manifest, and asks the user whether to go on if they differ. A missing manifest was already
   * asked about by {@link #validateRecordsFileChecksums}.
   * @return true if loading should continue, false if the user chose to abort
   */
  private boolean validateLibraryFileChecksum()
  {
    return confirmMismatchedFiles(parseIntegrityManifest(prefs.get(PrefKey.INTEGRITY_CHECKSUMS, "")), BIB_FILE_NAME::equals);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asks the user whether to go on loading if any of the given files has a checksum other than the
   * one the manifest names for it. A file whose checksum was not computed is not compared.
   * @return true if loading should continue, false if the user chose to abort
   */
  private boolean confirmMismatchedFiles(Map<String, String> manifest, Predicate<String> fileNameFilter)
  {
    List<String> mismatched = new ArrayList<>();

    for (Entry<String, String> entry : manifest.entrySet())
    {
      String filename = entry.getKey(),
             expected = entry.getValue(),
             actual   = xmlChecksums.get(filename);

      if (fileNameFilter.test(filename) && (actual != null) && (actual.equalsIgnoreCase(expected) == false))
        mismatched.add(filename);
    }

    if (mismatched.isEmpty())
      return true;

    boolean single = mismatched.size() == 1;

    StringBuilder sb = new StringBuilder();

    sb.append(single ? "A database file appears" : "One or more database files appear")
      .append(" to be out of sync. This can happen if the application ")
      .append("was interrupted during a save.\n\nMismatched file")
      .append(single ? "" : "s").append(":\n\n");

    mismatched.forEach(name -> sb.append(name).append('\n'));

    sb.append("\nIf ").append(single ? "this file was" : "these files were")
      .append(" manually edited on purpose, you can disregard this warning.\n\nContinue loading?");

    return confirmDialog(sb.toString(), "Continue", "Abort", false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Asks the user whether to go on loading when works are linked to reference manager
   * entries that the library file does not contain. The sync code unlinks a work itself
   * when its entry is deleted, so this only happens when the set of files is inconsistent:
   * a save that wrote the records files but not the library file, or a library file
   * replaced with an older copy. Continuing drops the links, which the next save makes
   * permanent; aborting lets the user put back a copy of the library file that has the
   * entries, since the links are stored with the works.
   * @return true if loading should continue, false if the user chose to abort
   */
  private boolean confirmUnlinkingWorks(List<HDT_Work> worksToUnlink)
  {
    if (worksToUnlink.isEmpty())
      return true;

    int count = worksToUnlink.size(), maxListed = 10;
    boolean single = count == 1;

    StringBuilder sb = new StringBuilder();

    sb.append(single ? "A work record is linked to a " : (count + " work records are linked to "))
      .append(bibLibraryUserFriendlyName()).append(single ? " entry that is" : " entries that are")
      .append(" not present in ").append(BIB_FILE_NAME).append(".\nThis can happen if the application ")
      .append("was interrupted during a save, or if ").append(BIB_FILE_NAME)
      .append(" was replaced with an older copy.\n\nAffected work").append(single ? "" : "s").append(":\n\n");

    worksToUnlink.stream().limit(maxListed).forEach(work -> sb.append(work.getID()).append(": ").append(work.defaultChoiceText()).append('\n'));

    if (count > maxListed)
      sb.append("(and ").append(count - maxListed).append(" more)\n");

    sb.append("\nIf you continue, ").append(single ? "the link" : "these links")
      .append(" will be removed, and the next save will make the removal permanent.\nIf a copy of ")
      .append(BIB_FILE_NAME).append(" that contains the ").append(single ? "entry" : "entries")
      .append(" is available, abort and restore it first.\n\nContinue loading?");

    return confirmDialog(sb.toString(), "Continue", "Abort", false);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static VersionNumber getVersionNumberSavingAs(Map<VersionNumber, VersionNumber> appVersionToMaxVersion)
  {
    return appVersionToMaxVersion.entrySet().stream()
      .filter(entry -> ComparableUtils.is(entry.getKey()).lessThanOrEqualTo(appVersion))
      .map(Entry::getValue)
      .max(Comparator.naturalOrder())
      .orElse(new VersionNumber(0));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean loadAllFromPersistentStorage(boolean creatingNew, HyperFavorites favorites, FilePath newRootFilePath, String hdbFileName) throws HDB_UnrecoverableInternalError
  {
    if (initialized == false)
      return false;

    if (getOtherLockOwner() != null)
      return false;

    if (FilePath.isEmpty(newRootFilePath) || strNullOrBlank(hdbFileName))
      return false;

    boolean dbChanged = FilePath.isEmpty(rootFilePath) || (rootFilePath.equals(newRootFilePath) == false);

    close(null);

    state = DBState.LOADING;

    rootFilePath = newRootFilePath.toRealFilePath();
    hdbFilePath = rootFilePath.resolve(hdbFileName);

    try
    {
      updateFilenameRules();
    }
    catch (IOException e)
    {
      errorPopup("Unable to write to database folder: " + getThrowableMessage(e));

      close(null);
      return false;
    }

    updateRunningInstancesFile(newRootFilePath);

    if (dbChanged)
      dbPreChangeHandlers.forEach(Runnable::run);

    upgradeWarnings.clear();
    EnumMap<RecordType, VersionNumber> recordTypeToDataVersion = new EnumMap<>(RecordType.class);
    SetMultimap<Integer, Integer> workIDtoInvIDs = LinkedHashMultimap.create(); // For backwards compatibility with records XML version 1.4

    cleanupOrphanedTempFiles();

    final List<FilePath> xmlFileList = recordXMLFileNames().map(this::xmlPath).toList();

    if (loadFromXMLFiles(xmlFileList, creatingNew, recordTypeToDataVersion, workIDtoInvIDs) == false)
    {
      close(null);
      return false;
    }

    try
    {
      for (HyperDataset<? extends HDT_Record> dataset : datasets.values())
        dataset.assignIDs();
    }
    catch (HDB_InternalError e)
    {
      errorPopup(e);

      close(null);
      return false;
    }

    try
    {
      readSettings();
    }
    catch (HyperDataException e)
    {
      errorPopup(e);

      close(null);
      return false;
    }

    // Records files left out of step with one another, as by a save that was interrupted, can
    // make bringing the records online fail (for example, a record naming a hub that its file
    // does not have), so the user is asked about them first

    if (validateRecordsFileChecksums() == false)
    {
      close(null);
      return false;
    }

    if (bringAllRecordsOnline() == false)
    {
      close(null);
      return false;
    }

    dbCreationDate = APP_GENESIS_INSTANT;

    try
    {
      applySettings(creatingNew, favorites);
    }
    catch (HyperDataException e)
    {
      errorPopup(e);

      close(null);
      return false;
    }

    if (checkDatabaseIdentity() == false)
    {
      close(null);
      return false;
    }

    try
    {
      resolvePointers();

      initializeAndPopulateFilePathRegistry();

      initBibLibraryLinkFromDBSettings();
    }
    catch (HyperDataException e)
    {
      errorPopup(e);

      close(null);
      return false;
    }

    if (validateLibraryFileChecksum() == false)
    {
      close(null);
      return false;
    }

    // Backwards compatibility with records XML version 1.10
    if (ComparableUtils.is(recordTypeToDataVersion.getOrDefault(hdtPositionVerdict, new VersionNumber(1))).lessThanOrEqualTo(new VersionNumber(1, 10)))
      HDT_Verdict.doInFavorConversion();

    // Backwards compatibility with records XML version 1.4
    if (workIDtoInvIDs.isEmpty() == false)
      doInvestigationConversion(workIDtoInvIDs);

    // Backwards compatibility with records XML version 1.3
    if (ComparableUtils.is(recordTypeToDataVersion.getOrDefault(hdtWorkType, new VersionNumber(1))).lessThanOrEqualTo(new VersionNumber(1, 3)))
      doConversionForThesisWorkType();

    loadMainTextTemplates();

    List<HDT_Work> worksToUnlink = new ArrayList<>();
    bibEntryKeyToWork.forEach((bibEntryKey, work) ->
    {
      // Unlink works from reference manager entries that aren't present to avoid data integrity errors
      if ((bibLibrary == null) || (bibLibrary.getEntryByKey(bibEntryKey) == null))
        worksToUnlink.add(work);
    });

    if (confirmUnlinkingWorks(worksToUnlink) == false)
    {
      close(null);
      return false;
    }

    worksToUnlink.forEach(work -> work.setBibEntryKey(""));

    HDT_RecordBase.setRootRecordDates();

    // Backwards compatibility with records XML version 1.7
    if (bibLibraryIsLinked() && ComparableUtils.is(recordTypeToDataVersion.getOrDefault(hdtWork, new VersionNumber(1))).lessThan(new VersionNumber(1, 8)))
      doBibDateConversion();

    showUpgradeWarning();

    state = DBState.ONLINE;
    dbLoadedHandlers.forEach(Runnable::run);

    rebuildMentions();
    checkWhetherFoldersExist();

    try
    {
      lock();
    }
    catch (IOException e)
    {
      warningPopup("An error occurred while writing lock file: " + getThrowableMessage(e));
    }

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Backwards compatibility with records XML version 1.7

  private void doBibDateConversion()
  {
    boolean wasRunningConversion = runningConversion;
    runningConversion = true;

    bibEntryKeyToWork.forEach((bibEntryKey, work) ->
    {
      BibliographicDate date = bibLibrary.getEntryByKey(bibEntryKey).getDateFromJson();

      if ((date.hasDay() || date.hasMonth()) && Objects.equals(date.year, work.getBibDate().year))
        work.setBibDate(date);
    });

    runningConversion = wasRunningConversion;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Backwards compatibility with records XML version 1.4

  private void doInvestigationConversion(SetMultimap<Integer, Integer> workIDtoInvIDs)
  {
    boolean wasRunningConversion = runningConversion;
    runningConversion = true;

    for (Entry<Integer, Collection<Integer>> entry : workIDtoInvIDs.asMap().entrySet())
    {
      List<HDT_Investigation> invList = entry.getValue().stream().map(investigations::getByID).toList();

      invList.forEach(inv -> inv.getMainText().addKeyworksIfNotPresent());

      MainText.setKeyWorkMentioners(works.getByID(entry.getKey()), invList, HDT_Investigation.class);
    }

    runningConversion = wasRunningConversion;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Backwards compatibility with records XML version 1.3

  private void doConversionForThesisWorkType()
  {
    int thesisID = HDT_WorkType.getIDbyEnum(wtThesis);

    HDT_WorkType thesisWorkType = workTypes.getByID(thesisID);

    try
    {
      if (thesisWorkType != null)
        changeRecordID(thesisWorkType, datasets.get(hdtWorkType).getNextID());

      createNewRecordFromState(new RecordState(hdtWorkType, thesisID, "Thesis", "Thesis", ""), true);
    }
    catch (HyperDataException e)
    {
      throw new AssertionError("Internal error while creating thesis work type record: " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void changeRecordID(HDT_Record record, int newID) throws HyperDataException
  {
    int oldID = record.getID();

    if (isProtectedRecord(record, false))
      throw new HyperDataException("That record's ID cannot be changed.");

    if (idAvailable(record.getType(), newID) == false)
      throw new HDB_InternalError(42973);

    changeRecordIDHandlers.forEach(handler -> handler.changeRecordID(record, newID));

    datasets.get(record.getType()).changeRecordID(oldID, newID);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void unlinkBibLibrary()
  {
    if (bibLibrary == null) return;

    bibLibrary.stopAndWait();

    boolean startWatcher = nullSwitch(getFolderTreeWatcher(), false, FolderTreeWatcher::stop);

    clearBibLinkData();

    FileDeletion.ofFile(xmlPath(BIB_FILE_NAME)).interactive().execute();

    if (startWatcher)
      getFolderTreeWatcher().createNewWatcherAndStart();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Clears all bibliographic link data associated with the current session.
   * This method resets stored library information, removes associated user preferences,
   * and triggers any registered change handlers.
   *
   * <p>Actions performed by this method:</p>
   * <ul>
   *   <li>Sets <code>bibLibrary</code> to null</li>
   *   <li>Forgets the checksum recorded for the library file, so that a save no longer checks that file
   *       for outside changes and the integrity manifest no longer lists it</li>
   *   <li>Clears bibliographic entry keys for all works</li>
   *   <li>Triggers registered handlers for bibliographic data changes</li>
   *   <li>Removes stored user identifiers and synchronization metadata from DB settings</li>
   *   <li>Deletes authentication-related credentials from DB settings (API key, access token, refresh token)</li>
   * </ul>
   * <p>This method does NOT delete the Bib.json file that has the reference manager entries.</p>
   *
   * @see #bibLibrary
   */
  private void clearBibLinkData()
  {
    bibLibrary = null;
    xmlChecksums.remove(BIB_FILE_NAME);

    works.forEach(work -> work.setBibEntryKey(""));

    bibChangedHandlers.forEach(Runnable::run);

    prefs.remove(PrefKey.BIB_USER_ID);
    prefs.remove(PrefKey.BIB_USER_NAME);
    prefs.remove(PrefKey.BIB_LIBRARY_VERSION);
    prefs.remove(PrefKey.BIB_LAST_SYNC_TIME);
    prefs.remove(PrefKey.BIB_LIBRARY_TYPE);

    prefs.remove(PrefKey.BIB_API_KEY);
    prefs.remove(PrefKey.BIB_ACCESS_TOKEN);
    prefs.remove(PrefKey.BIB_REFRESH_TOKEN);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void linkBibLibraryForUnitTest(LibraryWrapper<? extends BibEntry<?, ?>, ? extends BibCollection> libWrapper)
  {
    assertThatThisIsUnitTestThread();

    this.bibLibrary = libWrapper;
  }

  void unlinkBibLibraryForUnitTest()
  {
    assertThatThisIsUnitTestThread();

    this.bibLibrary = null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void linkBibLibrary(LibraryType libType, BibAuthKeys authKeys, String userID, String userName) throws IOException, ParseException, HyperDataException
  {
    if (bibLibrary != null)
      throw new HDB_InternalError(21174);

    FilePath bibJsonFilePath = xmlPath(BIB_FILE_NAME);

    if (bibJsonFilePath.exists())
    {
      boolean startWatcher = nullSwitch(getFolderTreeWatcher(), false, FolderTreeWatcher::stop);

      FileDeletion.ofFile(bibJsonFilePath).interactive().execute();

      if (startWatcher)
        getFolderTreeWatcher().createNewWatcherAndStart();
    }

    loadBibLibrary(libType, authKeys, userID, userName);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates the wrapper for the linked reference manager library from the given account
   * details and the library file, if there is one. {@link TestHyperDB} overrides this to
   * link an offline wrapper instead.
   */
  protected void loadBibLibrary(LibraryType libType, BibAuthKeys authKeys, String userID, String userName) throws IOException, ParseException, HyperDataException
  {
    if (bibLibrary != null)
      throw new HDB_InternalError(21173);

    bibLibrary = switch (libType)
    {
      case ltZotero   -> ZoteroWrapper  .create((ZoteroAuthKeys  ) authKeys, userID, userName, xmlPath(BIB_FILE_NAME));
      case ltMendeley -> MendeleyWrapper.create((MendeleyAuthKeys) authKeys, userID, userName, xmlPath(BIB_FILE_NAME));
    };

    bibChangedHandlers.forEach(Runnable::run);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean isProtectedRecord(HDT_Record record, boolean checkSubfolders)
  {
    int id = record.getID();
    RecordType type = record.getType();

    return isUnstoredRecord(id, type) || ((type == hdtFolder) && isSpecialFolder(id, checkSubfolders));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Determine whether the folder with the given ID is a special folder (root folder or one
   * returned by {@link #specialFolders()}), or--when {@code checkSubfolders} is true--whether
   * it is an ancestor of a special folder.
   *
   * @param id               The folder record ID to test
   * @param checkSubfolders  If true, recursively check whether any descendant is a special folder
   * @return True if the folder is special or contains a special folder
   */
  public boolean isSpecialFolder(int id, boolean checkSubfolders)
  {
    if (id < 1)
      return false;

    if ((id == ROOT_FOLDER_ID) || specialFolders().anyMatch(folder -> id == folder.getID()))
      return true;

    return checkSubfolders && folders.getByID(id).childFolders.stream().anyMatch(folder -> folder.isSpecial(true));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** @see #isUnstoredRecord(int, RecordType) */
  public static boolean isUnstoredRecord(HDT_Record record)
  {
    return isUnstoredRecord(record.getID(), record.getType());
  }

  /**
   * Returns true if and only if the id/type are reserved for root records that must always
   * exist and are not editable. They do not get saved to XML; they are always dynamically
   * regenerated on database load.
   * @param id The record ID
   * @param type The record type
   * @return The return value just described
   */
  public static boolean isUnstoredRecord(int id, RecordType type)
  {
    return switch (type)
    {
      case hdtNote, hdtDebate, hdtWorkLabel, hdtPersonGroup, hdtFolder, hdtGlossary -> id == 1;
      default -> false;
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * This is the main entry point for deleting a record in the database. This calls
   * the record's expire method to do pre-deletion cleanup (which may include deleting
   * other records) and then calls resolvePointers to actually remove the record, and
   * any other record that became expired in the process, from their HyperCores (this
   * is the actual deletion).
   * <p>
   * This method may be called during record expiration or during
   * pointer resolution. In either of those cases, it will clear the search key and
   * just expire the passed-in record and exit to prevent an unnecessary round of
   * pointer resolution.
   * <p>
   * If pointer resolution was already in progress, the flag is set to do another
   * iteration of pointer resolution, at which point the expired record will be cleaned
   * up by HyperCore.resolvePointers.
   * @param record The record to delete
   */
  public void deleteRecord(HDT_Record record)
  {
    if (deletionInProgress == false)
      startMentionsRebuildAfterDelete = false;

    Objects.requireNonNull(record, "Record to delete is null.");

    if ((record instanceof HDT_Hub hub) && hub.getSpokes().findAny().isPresent())
    {
      internalErrorPopup(58372);
      return;
    }

    if (record.isExpired())
    {
      errorPopup("The record has already been deleted.");
      return;
    }

    if (HDT_Record.isEmpty(record, false) || isProtectedRecord(record, true))
    {
      errorPopup("Unable to delete record.");
      return;
    }

    if (folderDeletionBypassEnabled && (record instanceof HDT_Folder))
      doFolderDeletionCheck(record);

    if (recordDeletionTestInProgress)
      mentionsIndex.stopRebuild();

    if (strNotNullOrBlank(record.getSearchKey()))
      startMentionsRebuildAfterDelete = true;

    try { setSearchKey(record, "", false, false, false); } catch (SearchKeyException e) { throw newAssertionError(e); }

    if (mentionsIndex.isRebuilding())
    {
      startMentionsRebuildAfterDelete = true;
      mentionsIndex.stopRebuild();
    }
    else
      mentionsIndex.removeRecord(record);

    if (deletionInProgress || pointerResolutionInProgress)
    {
      record.expire();

      if (pointerResolutionInProgress)
        resolveAgain = true;

      return;
    }

    deletionInProgress = true;
    deleteFileAnswer = mrNone;

    int recordID = record.getID();  // Save before expire() sets it to -1

    try
    {
      // Inside the try whose finally clears deletionInProgress, so that a failure while expiring (a
      // delete handler that throws, for instance) cannot leave the flag set; every later deletion would
      // then only expire its record (the branch above) and leave it in its HyperCore.

      globalLock.lock();

      try
      {
        record.expire();
      }
      finally
      {
        globalLock.unlock();
      }

      if (folderDeletionBypassEnabled && (record instanceof HDT_Folder folder))
      {
        // Folder deletions bypass resolvePointers because:
        // 1. doFolderDeletionCheck verifies no records point to this folder
        //    (including child folders; deleteFolderRecordTree always deletes depth-first)
        // 2. Severing the relation to the parent is done by expire()
        // We just need to remove the expired record from its HyperCore directly.

        removeExpiredFolder(recordID, folder);
      }
      else
      {
        // Clears stale pointers: when a record expires, it clears relations where it is the subject,
        // but relations where it is the object (i.e., other records pointing TO it) remain until
        // resolvePointers iterates through all records and has each one check for expired targets.

        // This is also where the record actually gets deleted (removed from its HyperCore)

        resolvePointers();

        // Defensive cleanup: if expire() and resolvePointers() work correctly, RelationSet internal
        // structures should already be consistent. This rebuilds the structures as a safety net.

        cleanupRelations();
      }
    }
    catch (HDB_InternalError e)
    {
      errorPopup(e);
    }
    finally
    {
      deletionInProgress = false;
      deleteFileAnswer = mrNone;

      FolderTreeWatcher watcher = getFolderTreeWatcher();

      if ((watcher != null) && watcher.isDisabled())
      {
        watcher.enable();
        watcher.createNewWatcherAndStart();
      }
    }

    if (startMentionsRebuildAfterDelete == false)
      return;

    rebuildMentions();
    startMentionsRebuildAfterDelete = false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Removes an expired folder from the folders dataset directly, bypassing resolvePointers.
   * This is safe for folders because doFolderDeletionCheck verifies no records point to
   * the folder, and expire() severs the relation to the parent.
   * @param folderID The ID of the folder (must be captured before expire() sets it to -1)
   * @param folder The expired folder to remove
   * @throws HDB_InternalError if the folder is not expired or not actually a folder
   */
  @SuppressWarnings("unchecked")
  private void removeExpiredFolder(int folderID, HDT_Folder folder) throws HDB_InternalError
  {
    if (deletionInProgress == false)
      throw new HDB_InternalError(78383);

    ((HyperDataset<HDT_Folder>) datasets.get(hdtFolder)).removeExpiredFolder(folderID, folder);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void doFolderDeletionCheck(HDT_Record record)
  {
    // Assert invariant: when deleting a folder, no records should point to it (incoming)
    // and it should not point to any non-folder records (outgoing).
    // The incoming check also covers child folders (via rtParentFolderOfFolder) which
    // deleteFolderRecordTree must delete depth-first before the parent.
    // Incoming non-folder relations are prevented by FileManager.canDeleteRow refusing a folder
    // whose contents are in use, and by HDT_Folder.delete detaching the folder's notes first.
    // If this assertion fails, a code path bypassed the guardrail or the schema changed unexpectedly.

    if (record.getType() != hdtFolder) return;

    HDT_Folder folder = (HDT_Folder) record;

    // Check incoming relations: no records of any type should point to this folder

    for (RelationType relType : getRelationsForObjType(hdtFolder, false))
      if (getSubjectList(relType, folder).isEmpty() == false)
        throw newAssertionError(73521);

    // Check outgoing relations: folder should not point to any non-folder records

    for (RelationType relType : getRelationsForSubjType(hdtFolder, false))
      if ((getObjType(relType) != hdtFolder) && (getObjectList(relType, folder, false).isEmpty() == false))
        throw newAssertionError(73522);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * For each record in the database, calls its resolvePointers method (which may cause the
   * record to become expired), and removes the record from its HyperCore ("deletes" it) if it
   * became expired.<br>
   * HDT_Record.expire is where delete handlers get called.
   * @throws HDB_InternalError If the record somehow entered the inconsistent
   * state of its ID being -1 but the expired flag was not set.
   */
  public void resolvePointers() throws HDB_InternalError
  {
    if (pointerResolutionInProgress)
      throw new HDB_InternalError(78382);

    boolean startMentionsRebuild = false;

    if (mentionsIndex.isRebuilding())
    {
      startMentionsRebuild = true;
      mentionsIndex.stopRebuild();
    }

    pointerResolutionInProgress = true;

    globalLock.lock();

    try
    {
      do
      {
        resolveAgain = false;

        for (HyperDataset<? extends HDT_Record> dataset : datasets.values())
          dataset.resolvePointers();

      } while (resolveAgain);
    }
    finally
    {
      globalLock.unlock();

      pointerResolutionInProgress = false;

      if (startMentionsRebuild)
        rebuildMentions();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * While records are brought online, every relation set posts the tree's update handlers to the FX
   * thread, which falls behind the thread doing the work; see {@link HyperTask#waitForFXThread()} for
   * what waiting for it every so many records does for the progress dialog. Four progress updates'
   * worth of records.
   */
  private static final int RECORDS_BETWEEN_FX_WAITS = 200;

  protected void bringAllDatasetsOnline(HyperTask task) throws HyperDataException, CancelledTaskException
  {
    try
    {
      for (Entry<RecordType, HyperDataset<? extends HDT_Record>> entry : datasets.entrySet()) // Folders must be brought online first. See HyperPath.registerCurrentPath
      {
        HyperDataset<? extends HDT_Record> dataset = entry.getValue();

        if (dataset.online)
          throw new HDB_InternalError(89842);

        for (HDT_Record record : accessors.get(entry.getKey()))
        {
          record.bringStoredCopyOnline(false);
          addToInitialNavList(record);

          if (task != null)
            task.incrementAndUpdateProgress(50, RECORDS_BETWEEN_FX_WAITS);
        }

        dataset.online = true;
      }

      addRootFolder();
    }
    catch (RestoreException e)
    {
      throw new HDB_InternalError(42837, e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected void readSettingsFromStream(InputStream is) throws HyperDataException
  {
    MessageDigest md = newMessageDigest();

    try (DigestInputStream dis = new DigestInputStream(is, md))
    {
      prefs = importSettings(dis);

      xmlChecksums.put(SETTINGS_FILE_NAME, digestHexStr(md));
    }
    catch (IOException | InvalidPreferencesFormatException e)
    {
      throw new HyperDataException("An error occurred while attempting to read database settings: " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static Preferences importSettings(InputStream is) throws IOException, InvalidPreferencesFormatException
  {
    return XmlSupport.importPreferences(is, XML_FILES_CHARSET).node("org").node("hypernomicon").node("model");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static FilePath settingsFilePath(FilePath rootPath) { return rootPath.resolve(DEFAULT_XML_PATH).resolve(SETTINGS_FILE_NAME); }

  /**
   * Reads the DBID saved in a database's settings file, without loading the database.
   *
   * @param rootPath the database's root folder
   * @return the saved DBID, or an empty string if the settings file has none (a database whose
   *         DBID has not been saved yet)
   * @throws IOException if the settings file cannot be read or is not a valid settings file
   */
  public static String readSavedDbID(FilePath rootPath) throws IOException
  {
    try (InputStream is = Files.newInputStream(settingsFilePath(rootPath).toPath()))
    {
      return importSettings(is).get(PrefKey.DB_ID, "");
    }
    catch (InvalidPreferencesFormatException e)
    {
      throw new IOException(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Applies the settings that {@link #readSettings} read, once the records are online: the favorites
   * and the special folders refer to records.
   */
  private void applySettings(boolean creatingNew, HyperFavorites favorites) throws HyperDataException
  {
    if (favorites != null)
      favorites.loadFromPrefNode();

    String versionStr = prefs.get(PrefKey.SETTINGS_VERSION, "");
    if (versionStr.isBlank())
      throw new HyperDataException("XML settings data version number not found.");

    VersionNumber settingsVersion = new VersionNumber(versionStr);
    checkVersion(creatingNew, settingsVersion, "the Settings XML file", appVersionToMinSettingsXMLVersion, appVersionToMaxSettingsXMLVersion);

    boolean writeFolderIDs = false;

    if (ComparableUtils.is(settingsVersion).lessThanOrEqualTo(new VersionNumber(1)))  // Backwards compatibility with settings version 1.0
    {
      papersFolder    = folders.getByID(2);
      booksFolder     = folders.getByID(3);
      miscFilesFolder = folders.getByID(4);
      picturesFolder  = folders.getByID(5);
      topicalFolder   = folders.getByID(6);
      unenteredFolder = folders.getByID(7);
      resultsFolder   = folders.getByID(8);
      xmlFolder       = HyperPath.folderRecordFor(getRootPath(DEFAULT_XML_PATH), true);

      writeFolderIDs = true;
    }
    else
    {
      xmlFolder       = folders.getByID(prefs.getInt(FolderIDPrefKey.XML       , -1));
      picturesFolder  = folders.getByID(prefs.getInt(FolderIDPrefKey.PICTURES  , -1));
      booksFolder     = folders.getByID(prefs.getInt(FolderIDPrefKey.BOOKS     , -1));
      papersFolder    = folders.getByID(prefs.getInt(FolderIDPrefKey.PAPERS    , -1));
      resultsFolder   = folders.getByID(prefs.getInt(FolderIDPrefKey.RESULTS   , -1));
      unenteredFolder = folders.getByID(prefs.getInt(FolderIDPrefKey.UNENTERED , -1));
      miscFilesFolder = folders.getByID(prefs.getInt(FolderIDPrefKey.MISC_FILES, -1));
      topicalFolder   = folders.getByID(prefs.getInt(FolderIDPrefKey.TOPICAL   , -1));
    }

    if (specialFolders().anyMatch(folder -> HDT_Record.isEmpty(folder, false)))
      throw new HyperDataException("Unable to load information about paths from database settings file.");

    // Critical folders must be unique
    // Non-critical overlaps (e.g. Books == Papers) are allowed

    checkUniqueSpecialFolder(xmlFolder      , "XML");
    checkUniqueSpecialFolder(resultsFolder  , "Search Results");
    checkUniqueSpecialFolder(unenteredFolder, "Works Not Entered Yet");

    if (writeFolderIDs)  // Backwards compatibility with settings version 1.0
    {
      prefs.putInt(FolderIDPrefKey.XML       , xmlFolder      .getID());
      prefs.putInt(FolderIDPrefKey.PICTURES  , picturesFolder .getID()); prefs.remove("picturesPath" );
      prefs.putInt(FolderIDPrefKey.BOOKS     , booksFolder    .getID()); prefs.remove("booksPath"    );
      prefs.putInt(FolderIDPrefKey.PAPERS    , papersFolder   .getID()); prefs.remove("papersPath"   );
      prefs.putInt(FolderIDPrefKey.RESULTS   , resultsFolder  .getID()); prefs.remove("resultsPath"  );
      prefs.putInt(FolderIDPrefKey.UNENTERED , unenteredFolder.getID()); prefs.remove("unenteredPath"); prefs.remove("unenteredPat");
      prefs.putInt(FolderIDPrefKey.MISC_FILES, miscFilesFolder.getID()); prefs.remove("suppFilesPath");
      prefs.putInt(FolderIDPrefKey.TOPICAL   , topicalFolder  .getID()); prefs.remove("topicsPath"   );
    }

    String dbCreationDateStr = prefs.get(PrefKey.DB_CREATION_DATE, "");
    if (strNotNullOrEmpty(dbCreationDateStr))
    {
      dbCreationDate = parseIso8601offset(dbCreationDateStr);

      if (dbCreationDate.isAfter(Instant.now())) // Creation date in template is year 9999 so it will be set
        dbCreationDate = Instant.now();          // to the current date when loaded for the first time
    }

    dbID = prefs.get(PrefKey.DB_ID, "");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("deprecation")
  private void initBibLibraryLinkFromDBSettings() throws HyperDataException
  {
    String bibUserID          = prefs.get(PrefKey.BIB_USER_ID     , ""),
           bibUserName        = prefs.get(PrefKey.BIB_USER_NAME   , ""),
           bibTypeDescriptor  = prefs.get(PrefKey.BIB_LIBRARY_TYPE, "");

    LibraryType libType = LibraryType.getByDescriptor(bibTypeDescriptor);

    if ((libType != LibraryType.ltMendeley) && ((libType != LibraryType.ltZotero) || bibUserID.isBlank()))
    {
      clearBibLinkData();
      return;
    }

    try
    {
      loadBibLibrary(libType, BibAuthKeys.loadFromDBSettings(libType), bibUserID, bibUserName);
    }
    catch (Exception e)
    {
      throw new HyperDataException("Unable to initialize link to " + libType.userFriendlyName + ": " + getThrowableMessage(e), e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void addRootFolder()
  {
    if ((registryAccessor != null) && registryAccessor.isActive())
      registryAccessor.addHyperPath(rootFilePath, getRootFolder().getPath());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String recordsTagName = "records", versionAttr = "version";

  static VersionNumber getVersionNumberFromXML(XMLEventReader eventReader) throws XMLStreamException
  {
    while (eventReader.hasNext())
    {
      XMLEvent event = eventReader.nextEvent();

      if (event.isStartElement() == false)
        continue;

      StartElement startElement = event.asStartElement();

      if (startElement.getName().getLocalPart().equals(tagRecord.name))
        return null;

      if (startElement.getName().getLocalPart().equals(recordsTagName) == false)
        continue;

      Iterator<Attribute> attributes = startElement.getAttributes();

      while (attributes.hasNext())
      {
        Attribute attribute = attributes.next();

        if (attribute.getName().toString().equals(versionAttr))
          return new VersionNumber(attribute.getValue());
      }
    }

    return new VersionNumber(1);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // Find the beginning of the next record element

  /**
   * Parses XML starting from the current cursor, skipping anything that is not the beginning of a record tag.<br>
   * Then parses the open tag, using its attributes to create a new RecordState (with no item values populated yet)
   * which is then returned. The cursor is left immediately after the end of the open tag for the record element.
   * @param eventReader Iterator for XML events
   * @param fileDescription How to describe the current file for purposes of error messages
   * @param dataVersion Version of data being loaded
   * @return The new RecordState object
   * @throws XMLStreamException if there is an error with the underlying XML.
   * @throws HyperDataException if there is no record type or an invalid record type in the record tag.
   */
  private static RecordState getNextRecordFromXML(XMLEventReader eventReader, String fileDescription, VersionNumber dataVersion) throws XMLStreamException, HyperDataException
  {
    while (eventReader.hasNext())
    {
      XMLEvent event = eventReader.nextEvent();

      if (event.isStartElement() == false)
        continue;

      StartElement startElement = event.asStartElement();
      if (startElement.getName().getLocalPart().equals(tagRecord.name) == false)
        continue;

      int id = -1;
      RecordType type = hdtNone;
      String sortKeyAttr = "", searchKey = "";
      String listName = "";  // Backwards compatibility with records XML version 1.10

      Iterator<Attribute> attributes = startElement.getAttributes();

      while (attributes.hasNext())
      {
        Attribute attribute = attributes.next();
        String attrName = attribute.getName().toString();
        Tag tag = getTag(attrName);

        switch (tag)
        {
          case tagID        : id = parseInt(attribute.getValue(), -1); break;
          case tagType      :

            type = parseTypeTagStr(attribute.getValue());
            if (type == hdtNone)
              throw new HyperDataException("Invalid record type: " + attribute.getValue() + (id > 0 ? (" ID: " + id) : "") + " File: " + fileDescription);

            break;

          case tagSortKey   : sortKeyAttr = attribute.getValue(); break;
          case tagSearchKey : searchKey   = attribute.getValue(); break;

          default           :

            if ("list_name".equals(attrName))
              listName = attribute.getValue();
            else
              throw new HyperDataException("Invalid attribute in record element: \"" + attrName + "\" File: " + fileDescription);

            break;
        }
      }

      if (type == hdtNone)
        throw new HyperDataException("Record with no type found." + (id > 0 ? (" ID: " + id) : "") + " File: " + fileDescription);

      checkForIllegalListNameAttribute(type, id, dataVersion, listName, fileDescription);

      // Backwards compatibility with records XML version 1.10
      // The HDT_Concept search key was always redundant, set to the same value as the corresponding HDT_Term's search key
      if ((type == hdtConcept) && ComparableUtils.is(dataVersion).lessThan(new VersionNumber(1, 11)))
        searchKey = "";

      RecordState xmlRecord = new RecordState(type, id, sortKeyAttr, "", searchKey);
      xmlRecord.stored = true;

      if (strNotNullOrEmpty(listName))
        ((HDI_OfflineString) xmlRecord.items.get(tagShortName)).set(listName);

      return xmlRecord;
    }

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Conditional check for legacy "list_name" attribute maintaining
   * backwards compatibility with records XML version 1.10.
   *
   * <ul>
   *   <li>In Hypernomicon v1.32.1 and lower, the "list_name" attribute was valid
   *       for position/argument verdicts.</li>
   *   <li>After that, the "list_name" attribute was retired in favor of the
   *       &lt;short_name&gt; child element.</li>
   *   <li>Hypernomicon never saves records without IDs; if id &lt; 1, the record
   *       was hand-edited, and legacy attributes are not allowed in that case.</li>
   * </ul>
   *
   * @param type Record type
   * @param id Record ID
   * @param dataVersion XML data version
   * @param listName Value for list_name
   * @param fileDescription How to describe the current XML file to the user
   * @throws HyperDataException if "list_name" is present but not allowed
   */
  private static void checkForIllegalListNameAttribute(RecordType type, int id, VersionNumber dataVersion, String listName, String fileDescription) throws HyperDataException
  {
    if (strNullOrEmpty(listName)) return;

    boolean disallowedType = (type != hdtPositionVerdict) && (type != hdtArgumentVerdict),
            invalidID      = id < 1,  // Legacy attribute cannot be used when hand-editing data
            tooNewVersion  = ComparableUtils.is(dataVersion).greaterThan(new VersionNumber(1, 10));

    if (disallowedType || invalidID || tooNewVersion)
      throw new HyperDataException("Invalid legacy attribute \"list_name\" in record element. File: " + fileDescription);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Create a new Hypernomicon record and initialize its data with information from
   * the passed-in record state
   *
   * @param <T> The record type
   * @param recordState The record state object containing information with which to initialize the record's fields
   *                    such as record type, ID, etc.
   * @param bringOnline Whether the new record should be brought online (included in indexes, etc.)
   * @return The new record
   * @throws DuplicateRecordException If a record already exists with the supplied type and ID
   * @throws RelationCycleException Only thrown if bringing online; should never happen because a record cannot already
   *                                be in relation with another record before it has been created
   * @throws HDB_InternalError If bringOnline is true but the database is not online, or some other internal error
   *                           happens while bringing record online
   * @throws SearchKeyException Only thrown if bringing online; if the recordState's search key was too short or is a duplicate of an existing search key
   * @throws RestoreException Only thrown if bringing online; should never happen because it only gets thrown when existing
   *                          data in the record (like the record's hub, or a term record's concept records) conflicts with
   *                          data in the recordState
   */
  @SuppressWarnings("unchecked")
  public <T extends HDT_RecordBase> T createNewRecordFromState(RecordState recordState, boolean bringOnline) throws DuplicateRecordException, RelationCycleException, HDB_InternalError, SearchKeyException, RestoreException
  {
    return (T) datasets.get(recordState.type).createNewRecord(recordState, bringOnline);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("unchecked")
  public <T extends HDT_RecordBase> T createNewBlankRecord(RecordType type)
  {
    try
    {
      return (T) datasets.get(type).createNewRecord(new RecordState(type), true);
    }
    catch (HDB_InternalError e)
    {
      errorPopup(e);
    }
    catch (DuplicateRecordException | RelationCycleException | SearchKeyException | RestoreException e) { throw newAssertionError(e); }

    return null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Checks that this version of Hypernomicon can load data saved in the given format version, and notes
   * whether the next save will upgrade it. The two maps are the ones in {@link org.hypernomicon.Const Const}
   * for the kind of data: each maps a version of Hypernomicon to the oldest format that version (and any
   * newer one) can load, and to the newest format that version (and any older one) saves.
   * <p>
   * If the data is older than the oldest format this version can load, or newer than the format it saves,
   * the load fails with a message naming the versions of Hypernomicon that could load it. Otherwise, if
   * the data is older than the format this version saves, and the database is not being created, the
   * kind of data is recorded for {@link #showUpgradeWarning()} along with the newest version of
   * Hypernomicon that will no longer be able to load it once it has been saved.
   *
   * @param creatingNew whether the database is being created, in which case the upgrade is expected and not noted
   * @param versionNumber the format version the data was saved in
   * @param dataName how messages refer to the data, such as "this XML record data" or "the Settings XML file"
   * @param appVersionToMinVersion for each version of Hypernomicon, the oldest format it can load
   * @param appVersionToMaxVersion for each version of Hypernomicon, the newest format it saves
   * @throws HyperDataException if this version of Hypernomicon cannot load the data
   */
  private void checkVersion(boolean creatingNew, VersionNumber versionNumber, String dataName,
                            Map<VersionNumber, VersionNumber> appVersionToMinVersion,
                            Map<VersionNumber, VersionNumber> appVersionToMaxVersion) throws HyperDataException
  {
    VersionNumber newestTooOldAppVersion = new VersionNumber(0),
                  oldestTooNewAppVersion = new VersionNumber(Integer.MAX_VALUE);

    for (Entry<VersionNumber, VersionNumber> entry : appVersionToMinVersion.entrySet())
      if (ComparableUtils.is(entry.getValue()).greaterThan(versionNumber))        // Too new
        if (ComparableUtils.is(entry.getKey()).lessThan(oldestTooNewAppVersion))  // Older than other too new ones
          oldestTooNewAppVersion = entry.getKey();

    if (ComparableUtils.is(oldestTooNewAppVersion).lessThanOrEqualTo(appVersion))
      throw new HyperDataException("A version of Hypernomicon older than v" + oldestTooNewAppVersion + " is required to load " + dataName + '.');

    for (Entry<VersionNumber, VersionNumber> entry : appVersionToMaxVersion.entrySet())
      if (ComparableUtils.is(entry.getValue()).lessThan(versionNumber))              // Too old
        if (ComparableUtils.is(entry.getKey()).greaterThan(newestTooOldAppVersion))  // Newer than other too old ones
          newestTooOldAppVersion = entry.getKey();

    if (ComparableUtils.is(newestTooOldAppVersion).greaterThanOrEqualTo(appVersion))
      throw new HyperDataException("A version of Hypernomicon newer than v" + newestTooOldAppVersion + " is required to load " + dataName + '.');

    VersionNumber savingAs = getVersionNumberSavingAs(appVersionToMaxVersion);

    if (creatingNew || (ComparableUtils.is(versionNumber).lessThan(savingAs) == false))
      return;

    // The cutoff is the newest version of Hypernomicon that cannot load what this build saves. It depends
    // only on the version this build saves as, not on the version the file is at now, so every file of
    // one kind of data records the same value here, however many there are.

    VersionNumber cutoff = appVersionToMaxVersion.entrySet().stream()
      .filter(entry -> ComparableUtils.is(entry.getValue()).lessThan(savingAs))
      .map(Entry::getKey)
      .max(Comparator.naturalOrder())
      .orElse(new VersionNumber(0));

    upgradeWarnings.put(dataName, cutoff);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Warns, in one popup, about everything {@link #checkVersion} found that the next save will write in
   * a newer format. This runs once the load is through its tasks and its prompts, rather than from
   * inside the record loading task as the warning used to: shown then, the popup was centered on the
   * progress dialog, held the load up until it was dismissed, and left the settings file to a second
   * popup, centered on the main window, after the load.
   * <p>
   * With more than one kind of data, the version named is the newer of the cutoffs, which is the right
   * one for the database as a whole: a version of Hypernomicon that cannot load one of the files cannot
   * open the database.
   */
  private void showUpgradeWarning()
  {
    if (upgradeWarnings.isEmpty()) return;

    warningPopup("When you save changes, " + String.join(" and ", upgradeWarnings.keySet()) + " will be upgraded and will no longer be compatible with Hypernomicon v" +
                 Collections.max(upgradeWarnings.values()) + " or older.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  protected void loadFromXMLStream(boolean creatingNew, InputStream is, EnumMap<RecordType, VersionNumber> recordTypeToDataVersion, SetMultimap<Integer, Integer> workIDtoInvIDs,
                                   String fileDescription, String fileName, long fileSize, HyperTask task) throws HyperDataException, CancelledTaskException
  {
    MessageDigest md = newMessageDigest();

    try (DigestInputStream dis = new DigestInputStream(is, md))
    {
      XMLInputFactory xmlInputFactory = XMLInputFactory.newInstance();

      // The next 3 lines are a workaround for https://bugs.openjdk.org/browse/JDK-8368902

      xmlInputFactory.setProperty("jdk.xml.totalEntitySizeLimit"     , 0);
      xmlInputFactory.setProperty("jdk.xml.maxGeneralEntitySizeLimit", 0);
      xmlInputFactory.setProperty("jdk.xml.entityExpansionLimit"     , 0);

      XMLEventReader eventReader = xmlInputFactory.createXMLEventReader(dis, XML_FILES_CHARSET.name());

      VersionNumber dataVersion = getVersionNumberFromXML(eventReader);

      if (dataVersion == null)
        throw new HyperDataException("XML record data version number not found. File: " + fileDescription);

      checkVersion(creatingNew, dataVersion, "this XML record data", appVersionToMinRecordsXMLVersion, appVersionToMaxRecordsXMLVersion);

//---------------------------------------------------------------------------

      // Main loop for single XML file
      // -----------------------------

      while (true)
      {
        RecordState xmlRecord = getNextRecordFromXML(eventReader, fileDescription, dataVersion);
        if (xmlRecord == null) break;

        boolean notDoneReadingRecord = eventReader.hasNext(), noItemTags = true;
        Map<Tag, HDI_OfflineBase> nestedItems = null;
        XMLEvent event = null;
        String nodeText = "";
        HDX_Element topLevelItemElement = null;

        // Loop for the elements in a single record
        // ----------------------------------------

        while (notDoneReadingRecord)
        {
          HyperTask.throwExceptionIfCancelled(task);

          event = eventReader.nextEvent();

          switch (event.getEventType())
          {

//---------------------------------------------------------------------------

            case XMLStreamConstants.START_ELEMENT :
            {
              HDX_Element hdxElement = HDX_Element.create(event.asStartElement(), xmlRecord, dataVersion);

              if (topLevelItemElement == null)
              {
                topLevelItemElement = hdxElement;
                nodeText = "";
                noItemTags = false;
                nestedItems = null;
              }
              else
              {
                if (nestedItems == null)
                  nestedItems = new LinkedHashMap<>();

                readNestedItem(xmlRecord, nestedItems, getRelation(xmlRecord.type, topLevelItemElement.getObjType(), false), hdxElement, eventReader);
              }

              break;
            }

//---------------------------------------------------------------------------

            case XMLStreamConstants.END_ELEMENT :
            {
              if ("record".equals(event.asEndElement().getName().getLocalPart()))
                notDoneReadingRecord = false;
              else
              {
                try
                {
                  switch (topLevelItemElement.getTag())
                  {
                    case tagCreationDate : xmlRecord.creationDate = parseIso8601offset(nodeText); break;
                    case tagModifiedDate : xmlRecord.modifiedDate = parseIso8601offset(nodeText); break;
                    case tagViewDate     : xmlRecord.viewDate =     parseIso8601offset(nodeText); break;

                    default              :

                      if ((topLevelItemElement.getTag() == tagInvestigation) && (xmlRecord.type == hdtWork))
                        workIDtoInvIDs.put(xmlRecord.id, topLevelItemElement.getObjID());
                      else
                      {
                        // Backwards compatibility for record data version 1.7 or lower
                        if ((topLevelItemElement instanceof HDX_BibDateElement) && strNotNullOrBlank(nodeText) && ComparableUtils.is(dataVersion).greaterThan(new VersionNumber(1, 7)))
                          throw new HyperDataException(tagBibDate.name + " XML tags can only have attributes, not text. Found text: " + nodeText);

                        xmlRecord.setItemFromXML(topLevelItemElement, nodeText, nestedItems);
                      }
                  }
                }
                catch (DateTimeParseException e)
                {
                  throw new HyperDataException(e);
                }

                topLevelItemElement = null;
                nodeText = "";
              }

              break;
            }

//---------------------------------------------------------------------------

            case XMLStreamConstants.CHARACTERS   :
            {
              nodeText = nodeText + event.asCharacters().getData();
              break;
            }

//---------------------------------------------------------------------------

            case XMLStreamConstants.END_DOCUMENT :
            {
              notDoneReadingRecord = false;
              break;
            }

//---------------------------------------------------------------------------

            default : break;
          }

        }  // End of loop for the elements in a single record

//---------------------------------------------------------------------------

        if (noItemTags)
        {
          // Backwards compatibility with records XML version 1.10
          if (((xmlRecord.type == hdtPositionVerdict) || (xmlRecord.type == hdtArgumentVerdict)) && ComparableUtils.is(dataVersion).lessThan(new VersionNumber(1, 11)))
            ((HDI_OfflineString) xmlRecord.items.get(tagName)).set(nodeText);
          else
            xmlRecord.setItemFromXML(null, nodeText, null);
        }

        if (isUnstoredRecord(xmlRecord.id, xmlRecord.type) == false)
        {
          try
          {
            createNewRecordFromState(xmlRecord, false);
          }
          catch (RelationCycleException | SearchKeyException e) { throw newAssertionError(e); }

          VersionNumber previousDataVersion = recordTypeToDataVersion.get(xmlRecord.type);

          if (previousDataVersion == null)
            recordTypeToDataVersion.put(xmlRecord.type, dataVersion);
          else if (previousDataVersion.equals(dataVersion) == false)
            throw new HyperDataException("Multiple " + HyperDB.getTypeName(xmlRecord.type) + " records found with incompatible XML record data version numbers. ID: " + xmlRecord.id + " File: " + fileDescription);
        }

        if ((task != null) && (event != null))
          task.updateProgress(task.completedCount + event.getLocation().getCharacterOffset(), task.totalCount);

      }  // End of main loop for single XML file

      if (task != null)
        task.completedCount += fileSize;
    }
    catch (IOException | DuplicateRecordException | InvalidItemException e)
    {
      throw new HyperDataException(e);
    }
    catch (XMLStreamException e)
    {
      throw new HyperDataException("File: " + fileDescription + System.lineSeparator() + getThrowableMessage(e), e);
    }
    catch (RestoreException e)
    {
      throw new HDB_InternalError(42838, e);
    }

    xmlChecksums.put(fileName, digestHexStr(md));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void initNestedItems(RecordState xmlRecord, Map<Tag, HDI_OfflineBase> nestedItems, RelationType relation) throws HDB_InternalError
  {
    Property<HDI_OfflineBase> item = new SimpleObjectProperty<>();

    for (HDI_Schema schema : relationSets.get(relation).getSchemas())
    {
      item.setValue(switch (schema.category())
      {
        case hdcBoolean       -> new HDI_OfflineBoolean      (schema, xmlRecord);
        case hdcTernary       -> new HDI_OfflineTernary      (schema, xmlRecord);
        case hdcString        -> new HDI_OfflineString       (schema, xmlRecord);
        case hdcNestedPointer -> new HDI_OfflineNestedPointer(schema, xmlRecord);

        default               -> throw new HDB_InternalError(78936);
      });

      schema.tags().forEach(tag -> nestedItems.put(tag, item.getValue()));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void readNestedItem(RecordState xmlRecord, Map<Tag, HDI_OfflineBase> nestedItems, RelationType relationType, HDX_Element hdxElement, XMLEventReader eventReader) throws XMLStreamException, HyperDataException
  {
    boolean notDone = eventReader.hasNext();
    StringBuilder nodeText = new StringBuilder();

    if (nestedItems.isEmpty())
      initNestedItems(xmlRecord, nestedItems, relationType);

    while (notDone)
    {
      XMLEvent event = eventReader.nextEvent();

      switch (event.getEventType())
      {
        case XMLStreamConstants.START_ELEMENT :

          throw new HyperDataException("Too many nested elements in XML");

        case XMLStreamConstants.CHARACTERS :

          nodeText.append(event.asCharacters().getData());
          break;

        case XMLStreamConstants.END_ELEMENT  : // fall through
        case XMLStreamConstants.END_DOCUMENT :

          notDone = false;
          break;

        default :
          break;
      }
    }

    HDI_OfflineBase item = nestedItems.get(hdxElement.getTag());

    if (item == null) throw new InvalidItemException(xmlRecord.id, xmlRecord.type, "(nested) " + hdxElement.getTag().name);

    item.setFromXml(hdxElement, nodeText.toString(), null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Adds a record to the initial navigation list if it meets specific criteria.
   * Ensures that the list maintains a history of recently viewed records in past
   * sessions, of length no larger than INITIAL_NAV_LIST_SIZE.
   *
   * @param record the record to be added to the initial navigation list.
   */
  private void addToInitialNavList(HDT_Record record)
  {
    if (isUnstoredRecord(record)) return;

    switch (record.getType())
    {
      case hdtArgument    : case hdtDebate   : case hdtPosition : case hdtInvestigation :
      case hdtPersonGroup : case hdtMiscFile : case hdtNote     : case hdtPerson        :
      case hdtInstitution : case hdtConcept  : case hdtWork     : case hdtWorkLabel     :
        break;
      default:
        return;
    }

    int ndx = addToSortedList(initialNavList, record, Comparator.comparing(HDT_Record::getViewDate));

    if ((record.getType() == hdtInvestigation) || (record.getType() == hdtPerson))
      if (removePersonIfAdjacentToInvestigation(record, ndx, ndx - 1) == false)
          removePersonIfAdjacentToInvestigation(record, ndx, ndx + 1);

    while (initialNavList.size() > INITIAL_NAV_LIST_SIZE)
      initialNavList.removeFirst();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Potentially removes a person record from the initial navigation list if it is
   * adjacent to an investigation record for that person viewed at close to the same
   * time, since they represent the same tab.
   *
   * @param record the record being checked.
   * @param ndx the index of the current record in the navigation list.
   * @param otherNdx the index of the adjacent record being checked for removal.
   * @return true if a person record was successfully removed; false otherwise.
   */
  private boolean removePersonIfAdjacentToInvestigation(HDT_Record record, int ndx, int otherNdx)
  {
    if ((otherNdx < 0) || (otherNdx == initialNavList.size()))
      return false;

    HDT_Record otherRecord = initialNavList.get(otherNdx);

    if (milliDiff(record.getViewDate(), otherRecord.getViewDate()) > 200L)
      return false;

    if ((record.getType() == hdtInvestigation) && (otherRecord.getType() == hdtPerson))
    {
      if (otherRecord == ((HDT_Investigation)record).person.get())
      {
        initialNavList.remove(otherNdx);
        return true;
      }
    }
    else if ((record.getType() == hdtPerson) && (otherRecord.getType() == hdtInvestigation))
    {
      if (record == ((HDT_Investigation)otherRecord).person.get())
      {
        initialNavList.remove(ndx);
        return true;
      }
    }

    return false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void close(Set<RecordType> datasetsToKeep) throws HDB_UnrecoverableInternalError
  {
    boolean bringOnline = datasetsToKeep != null; // Datasets remain online through process of creating a new database

    nullSwitch(bibLibrary, LibraryWrapper::stopAndWait);  // A sync must not go on changing entries and works while they are cleared

    nullSwitch(getFolderTreeWatcher(), FolderTreeWatcher::stop);

    nullSwitch(getFullTextIndexer(), FullTextIndexer::close);

    FilePath.setIndexEventHook(null);

    unlock();

    mentionsIndex.stopRebuild();
    mentionsIndex.clear();

    state = DBState.CLOSED;
    updateRunningInstancesFile(FilePath.of(""));
    clearAllDataSets(datasetsToKeep);

    try
    {
      cleanupRelations();
    }
    catch (HDB_InternalError e)
    {
      state = DBState.UNRECOVERABLE_ERROR;
      throw new HDB_UnrecoverableInternalError(e);
    }

    if (registryAccessor != null)
    {
      registryAccessor.clear();
      registryAccessor = null;
    }

    HyperPath.setRegistryAccessor(null);

    initialNavList   .clear();
    mainTextTemplates.clear();
    keyWorkIndex     .clear();
    displayedAtIndex .clear();
    bibEntryKeyToWork.clear();
    xmlChecksums     .clear();

    if (bibLibrary != null)
      clearBibLinkData();

    if (prefs != null)
    {
      prefs.remove(PrefKey.TERM_REQUIRE_SEARCH_KEY);  // Remove setting so it can default to true for new database

      if (datasetsToKeep == null)
        prefs = null;
    }

    try
    {
      RecordState recordState = new RecordState(hdtFolder, ROOT_FOLDER_ID);
      createNewRecordFromState(recordState, bringOnline);

      recordState = new RecordState(hdtDebate, 1);
      ((HDI_OfflineString) recordState.items.get(tagName)).set("All debates");
      createNewRecordFromState(recordState, bringOnline);

      recordState = new RecordState(hdtNote, 1);
      ((HDI_OfflineString) recordState.items.get(tagName)).set("All notes");
      createNewRecordFromState(recordState, bringOnline);

      recordState = new RecordState(hdtWorkLabel, 1);
      ((HDI_OfflineString) recordState.items.get(tagText)).set("All labels");
      createNewRecordFromState(recordState, bringOnline);

      recordState = new RecordState(hdtPersonGroup, 1);
      ((HDI_OfflineString) recordState.items.get(tagName)).set("All groups");
      createNewRecordFromState(recordState, bringOnline);

      recordState = new RecordState(hdtGlossary, 1);
      ((HDI_OfflineString) recordState.items.get(tagName)).set(HDT_Glossary.ROOT_GLOSSARY_NAME);
      ((HDI_OfflineBoolean) recordState.items.get(tagActive)).set(true);
      createNewRecordFromState(recordState, bringOnline);

      dbCloseHandlers.forEach(Runnable::run);
    }
    catch (DuplicateRecordException | RelationCycleException | SearchKeyException | RestoreException e)
    {
      throw newAssertionError(e);
    }
    catch (HDB_InternalError e)
    {
      state = DBState.UNRECOVERABLE_ERROR;
      throw new HDB_UnrecoverableInternalError(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void clearAllDataSets(Set<RecordType> datasetsToKeep)
  {
    if (datasetsToKeep != null) // It should only be non-null when a new database is being created
      datasetsToKeep.addAll(EnumSet.of(hdtWorkType, hdtPositionVerdict, hdtArgumentVerdict, hdtInstitutionType));

    datasets.forEach((type, dataset) -> {
      if ((datasetsToKeep == null) || (datasetsToKeep.contains(type) == false))
        dataset.removeAll(datasetsToKeep != null); }); // Datasets remain online through process of creating a new database

    searchKeys.removeAll();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean newDB(FilePath newPath, String hdbFileName, Set<RecordType> datasetsToKeep, Map<String, String> folderMap) throws HDB_InternalError
  {
    if (isOffline()) return false;

    if (datasetsToKeep == null)
      datasetsToKeep = EnumSet.noneOf(RecordType.class);

    close(datasetsToKeep);

    dbCreationDate = Instant.now();
    prefs.put(PrefKey.DB_CREATION_DATE, dateTimeToIso8601offset(dbCreationDate));

    dbID = randomAlphanumericStr(16);
    prefs.put(PrefKey.DB_ID, dbID);

    rootFilePath = newPath.toRealFilePath();
    saveSourcePathToSystemSettings(newPath.toString());
    hdbFilePath = rootFilePath.resolve(hdbFileName);

    addRootFolder();

    HDT_RecordBase.setRootRecordDates();

    try
    {
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID    , DEFAULT_XML_PATH, FolderIDPrefKey.XML       );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 1, folderMap       , FolderIDPrefKey.PAPERS    );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 2, folderMap       , FolderIDPrefKey.BOOKS     );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 3, folderMap       , FolderIDPrefKey.MISC_FILES);
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 4, folderMap       , FolderIDPrefKey.PICTURES  );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 5, folderMap       , FolderIDPrefKey.TOPICAL   );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 6, folderMap       , FolderIDPrefKey.UNENTERED );
      createSpecialFolderRecord(DEFAULT_XML_FOLDER_ID + 7, folderMap       , FolderIDPrefKey.RESULTS   );
    }
    catch (RelationCycleException | DuplicateRecordException | SearchKeyException | RestoreException e)
    {
      throw new HDB_InternalError(64642);
    }

    resolvePointers();

    initializeAndPopulateFilePathRegistry();

    state = DBState.LOADED_BUT_OFFLINE;
    updateRunningInstancesFile(rootFilePath);

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Populate the {@link FilePathRegistry} with all filesystem paths under the database root,
   * acquire the {@link RegistryAccessor}, and distribute it to authorized components.
   */
  private void initializeAndPopulateFilePathRegistry()
  {
    startingDBSession = true;

    try
    {
      registryAccessor = FilePathRegistry.getAccessor();
      populateFilePathRegistry();

      HyperPath.setRegistryAccessor(registryAccessor);

      ftsEnabledForCurDB = (app != null) && (app.prefs.node(PrefKey.FTS_DISABLED_DBS).getBoolean(dbID, false) == false);   // decide (and cache) FTS-enabled for this session from the live pref (a null App, e.g. in unit tests, leaves FTS off)

      garbageCollectDatabaseRegistry();   // hoisted out of the nullSwitch so stale indexes for other databases are cleaned up even when FTS is disabled for this one

      if (ftsEnabledOnThisComputer() == false)
      {
        // FTS is disabled for this database on this computer (getFullTextIndexer() returns null below, so the index is never opened).
        // Delete its now-unused index content here, while it is guaranteed not open, to reclaim disk space. The exclusions list
        // survives so a later re-enable doesn't lose it.

        FilePath disabledIndexDir = DatabaseRegistry.resolveIndexDir(dbID);

        if ((FilePath.isEmpty(disabledIndexDir) == false) && disabledIndexDir.exists())
          FullTextIndexer.deleteIndexContents(disabledIndexDir);
      }

      nullSwitch(getFullTextIndexer(), indexer ->
      {
        try
        {
          FilePath indexDir = DatabaseRegistry.resolveIndexDir(dbID);

          if (indexDir != null)
          {
            // Without the browser engine (missing license key or startup failure), PDF text
            // extraction is impossible and every PDF would be recorded as a failed index entry,
            // so treat indexing as off; the existing index stays online and searchable.

            boolean ftsIndexingEnabled = app.prefs.getBoolean(PrefKey.FTS_INDEXING_ENABLED, true) && (jxBrowserDisabled == false);
            int ftsThreadCount = app.prefs.getInt(PrefKey.FTS_THREAD_COUNT, -1);

            indexer.bringOnline(rootFilePath, indexDir, registryAccessor, filePath -> isProtectedFile(filePath, false));

            nullSwitch(indexer.exclusionsReadError(), readError -> warningPopup
            (
              "Full-text search could not read its list of excluded folders and file masks:\n\n" + readError + "\n\n" +
              "Until the list can be read, nothing is excluded from indexing.\nThe file is left as it is:\n\n" +
              indexer.exclusionsFilePath() + "\n\n" +
              "If the exclusions are changed in Settings, a copy of that file is kept beside it."
            ));

            if (ftsIndexingEnabled)
            {
              indexer.startIndexing(ftsThreadCount);

              nullSwitch(getFolderTreeWatcher(), ftw -> ftw.setGeneralEventHook(indexer::queueEvent));

              FileDeletion.addPostDeletionHook(path -> indexer.queueEvent(IndexEvent.delete(path, path.isDirectory())));

              FilePath.setIndexEventHook(indexer::queueEvent);
            }
          }
        }
        catch (IOException e) { logThrowable(e); }
      });
    }
    finally
    {
      startingDBSession = false;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void createSpecialFolderRecord(int id, Map<String, String> folderMap, String prefKey) throws DuplicateRecordException, RelationCycleException, HDB_InternalError, SearchKeyException, RestoreException
  {
    createSpecialFolderRecord(id, folderMap.get(prefKey), prefKey);
  }

  private void createSpecialFolderRecord(int id, String name, String prefKey) throws DuplicateRecordException, RelationCycleException, HDB_InternalError, SearchKeyException, RestoreException
  {
    RecordState recordState = new RecordState(hdtFolder, id);
    ((HDI_OfflinePath) recordState.items.get(tagFileName)).setFileName(name);
    ((HDI_OfflinePath) recordState.items.get(tagParentFolder)).setFolderID(ROOT_FOLDER_ID);
    createNewRecordFromState(recordState, true);
    prefs.putInt(prefKey, recordState.id);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Set<Tag> getTagsByRecordType(RecordType recordType, boolean substituteMainText)
  {
    EnumSet<Tag> tags = EnumSet.noneOf(Tag.class);

    if (datasets.containsKey(recordType))
      tags.addAll(datasets.get(recordType).getTags(false, substituteMainText));
    else
      tags = datasets.values().stream().flatMap(dataset -> dataset.getTags(false, substituteMainText).stream())
                                       .collect(toCollection(() -> EnumSet.noneOf(Tag.class)));
    return tags;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public HDI_Schema getSchema(RecordType type, Tag tag)
  {
    return nullSwitch(datasets.get(type), null, dataset -> dataset.getSchema(tag));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Collection<HDI_Schema> getSchemasByRecordType(RecordType type)
  {
    return nullSwitch(datasets.get(type), null, HyperDataset::getSchemas);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Set<HDI_Schema> getSchemasByTag(Tag tag)
  {
    return datasets.values().stream().map(dataset -> dataset.getSchema(tag)).filter(Objects::nonNull).collect(toSet());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final int DEFAULT_XML_FOLDER_ID = 2; // 2 is the default for new databases. Old ones may have 9 as the XML folder ID.

  public static final int ROOT_FOLDER_ID = 1;

  public static final Charset XML_FILES_CHARSET = StandardCharsets.UTF_8;

  public static final String

    BIB_FILE_NAME = "Bib.json",
    ZOTERO_TEMPLATE_FILE_NAME = "ZoteroTemplates.json",
    ZOTERO_CREATOR_TYPES_FILE_NAME = "ZoteroCreatorTypes.json",
    DESC_TEMPLATE_FOLDER_NAME = "Description templates",
    DEFAULT_XML_PATH = "XML",
    DEFAULT_PICTURES_PATH = "Pictures",
    DEFAULT_BOOKS_PATH = "Books",
    DEFAULT_PAPERS_PATH = "Papers",
    DEFAULT_UNENTERED_PATH = "Works not entered yet",
    DEFAULT_MISC_FILES_PATH = "Misc",
    DEFAULT_RESULTS_PATH = "Search results",
    DEFAULT_TOPICAL_PATH = "Topical",
    SETTINGS_FILE_NAME = "Settings.xml";

  protected static final String

    LOCK_FILE_NAME = "dblock.dat",
    REQUEST_MSG_FILE_NAME = "request_message.dat",
    RESPONSE_MSG_FILE_NAME = "response_message.dat";

  private static final String

    OTHER_FILE_NAME = "Other.xml",
    PERSON_FILE_NAME = "People.xml",
    INSTITUTION_FILE_NAME = "Institutions.xml",
    INVESTIGATION_FILE_NAME = "Investigations.xml",
    DEBATE_FILE_NAME = "Debates.xml",
    ARGUMENT_FILE_NAME = "Arguments.xml",
    POSITION_FILE_NAME = "Positions.xml",
    WORK_FILE_NAME = "Works.xml",
    TERM_FILE_NAME = "Terms.xml",
    FILE_FILE_NAME = "Files.xml",
    NOTE_FILE_NAME = "Notes.xml",
    HUB_FILE_NAME = "Hubs.xml";

//---------------------------------------------------------------------------

  protected static Stream<String> recordXMLFileNames()
  {
    return Stream.of(OTHER_FILE_NAME,  PERSON_FILE_NAME,   INSTITUTION_FILE_NAME, INVESTIGATION_FILE_NAME,
                     DEBATE_FILE_NAME, ARGUMENT_FILE_NAME, POSITION_FILE_NAME,    WORK_FILE_NAME,
                     TERM_FILE_NAME,   FILE_FILE_NAME,     NOTE_FILE_NAME,        HUB_FILE_NAME);
  }

  public static Stream<String> allXMLFileNames()
  {
    return Stream.concat(recordXMLFileNames(), Stream.of(SETTINGS_FILE_NAME));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns true if the given path is an inter-computer communication file
   * (lock file, request message, or response message). These files live in
   * the database root but are never associated with database records.
   */
  public boolean isInterComputerFile(FilePath filePath)
  {
    return filePath.equals(getRequestMessageFilePath (false)) ||
           filePath.equals(getResponseMessageFilePath(false)) ||
           filePath.equals(getLockFilePath           (false));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public boolean isProtectedFile(FilePath filePath, boolean checkSubfolders)
  {
    if (filePath.equals(rootFilePath)) return true;

    HDT_Folder folder = HyperPath.existingFolderRecordAtExactly(filePath);

    if ((folder != null) && isProtectedRecord(folder, checkSubfolders))
      return true;

    FilePath xmlPath = xmlPath();

    if ((filePath.getParent().equals(rootFilePath) == false) &&
        (filePath.getParent().equals(xmlPath     ) == false))   return false;

    return filePath.equals(hdbFilePath) ||
           isInterComputerFile(filePath) ||
           filePath.equals(xmlPath.resolve(SETTINGS_FILE_NAME     )) ||
           filePath.equals(xmlPath.resolve(PERSON_FILE_NAME       )) ||
           filePath.equals(xmlPath.resolve(PERSON_FILE_NAME       )) ||
           filePath.equals(xmlPath.resolve(OTHER_FILE_NAME        )) ||
           filePath.equals(xmlPath.resolve(INSTITUTION_FILE_NAME  )) ||
           filePath.equals(xmlPath.resolve(INVESTIGATION_FILE_NAME)) ||
           filePath.equals(xmlPath.resolve(DEBATE_FILE_NAME       )) ||
           filePath.equals(xmlPath.resolve(ARGUMENT_FILE_NAME     )) ||
           filePath.equals(xmlPath.resolve(POSITION_FILE_NAME     )) ||
           filePath.equals(xmlPath.resolve(WORK_FILE_NAME         )) ||
           filePath.equals(xmlPath.resolve(TERM_FILE_NAME         )) ||
           filePath.equals(xmlPath.resolve(FILE_FILE_NAME         )) ||
           filePath.equals(xmlPath.resolve(NOTE_FILE_NAME         )) ||
           filePath.equals(xmlPath.resolve(HUB_FILE_NAME          )) ||
           filePath.equals(xmlPath.resolve(BIB_FILE_NAME          ));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Collects records that are related to the given record through the database's relation
   * system, populating {@code set} with up to {@code max} results. This is used in two
   * contexts: the File Manager populates its record table with relatives of whatever folder
   * or file is selected, and {@link org.hypernomicon.model.items.HyperPath#getRecordsString()
   * HyperPath.getRecordsString()} builds a summary of associated records for display in
   * tooltips and for determining whether a folder is in use.
   *
   * <p>When {@code gettingNotesForFile} is true, note records associated with the parent
   * folder are included first. This handles two File Manager scenarios: if the selected file
   * has no associated record (in which case {@code record} is the parent folder and only its
   * notes are returned), or if the file does have a record (in which case the parent folder's
   * notes are prepended to the record's own relatives).
   *
   * <p>After any folder notes, the method traverses all relation types where the record's type
   * appears as subject or object, skipping any relation whose target type is {@code hdtFolder}
   * since no caller uses folder relatives.
   *
   * <p>Results are added in insertion order (the set is a {@link LinkedHashSet}). If the
   * number of results reaches {@code max}, collection stops early and the method returns
   * {@code true} to indicate that more results exist. Pass a negative value for {@code max}
   * to collect all relatives with no limit.
   *
   * @param record              the record whose relatives to collect
   * @param set                 receives the collected relatives; cleared before use
   * @param max                 maximum number of relatives to collect, or negative for no limit
   * @param gettingNotesForFile if true, include notes from the parent folder (see above)
   * @return true if collection was truncated because the result count reached {@code max}
   */
  public boolean getRelatives(HDT_RecordWithPath record, LinkedHashSet<HDT_Record> set, int max, boolean gettingNotesForFile)
  {
    set.clear();

    if (gettingNotesForFile)
    {
      // If gettingNotesForFile is true, then there are two scenarios.
      //   1. If "record" is a folder, then we are getting the "relatives" for a file with no associated record, i.e., any note record associated with the parent folder.
      //   2. If "record" is NOT a folder, then we are getting relatives of a file with an associated record in the File Manager and want to include any notes associated with the parent folder,
      //      as well as the record's other relatives.

      if (record.getType() == hdtFolder)
      {
        HDT_Folder folder = (HDT_Folder) record;

        for (HDT_Note note : folder.notes)
        {
          if (set.size() == max)
            return true;

          set.add(note);
        }

        return false; // We are getting "relatives" of a file row with no associated record; only the parent folder's notes should be returned in this case.
      }

      HDT_Folder folder = record.parentFolder();
      if ((folder != null) && (folder.notes.isEmpty() == false))
      {
        for (HDT_Note note : folder.notes)
        {
          if (set.size() == max)
            return true;

          set.add(note);
        }
      }
    }

    for (RelationType relType : getRelationsForSubjType(record.getType(), false))
    {
      if (getObjType(relType) == hdtFolder)
        continue;

      for (HDT_Record obj : getObjectList(relType, record, false))
      {
        if (set.size() == max)
          return true;

        set.add(obj);
      }
    }

    for (RelationType relType : getRelationsForObjType(record.getType(), false))
    {
      if (getSubjType(relType) == hdtFolder)
        continue;

      for (HDT_Record subj : getSubjectList(relType, record))
      {
        if (set.size() == max)
          return true;

        set.add(subj);
      }
    }

    return false;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void handleBibEntryKeyAssocation(String key, HDT_Work work, boolean affirm)
  {
    if (affirm)
      bibEntryKeyToWork.put(key, work);
    else
      bibEntryKeyToWork.remove(key);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void handleKeyWork(HDT_RecordWithMainText record, HDT_RecordWithAuthors<? extends RecordAuthors> keyWorkRecord, boolean affirm)
  {
    if (affirm)
      keyWorkIndex.put(keyWorkRecord, record);
    else
      keyWorkIndex.remove(keyWorkRecord, record);  // The multimap drops the key work's entry with its last mentioner, so a deleted work's does not stay for the session

    nullSwitch(keyWorkHandlers.get(record.getType()), handler -> runInFXThread(() -> handler.handle(keyWorkRecord, record, affirm)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Registers or unregisters a display item: the text {@code displayer} now shows, or no longer
   * shows, the record {@code displayed}.
   * @param displayer The MainText object whose display items name the record
   * @param displayed The record the display item names
   * @param affirm True to register, false to unregister
   */
  public void handleDisplayRecord(MainText displayer, HDT_RecordWithMainText displayed, boolean affirm)
  {
    if (affirm)
      displayedAtIndex.addForward(displayed, displayer);
    else
      displayedAtIndex.removeForward(displayed, displayer);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns the records whose text displays the given record, each as its main spoke. The index
   * is keyed by the record a display item names, so uniting, disuniting and deleting need no
   * re-keying of that side. A displayer of any member of a unity shows the text the members
   * share, so the members of a unity report the displayers of all of them.
   * @param displayed The record being displayed
   * @return A stream of the displayers' main spokes
   */
  public Stream<HDT_RecordWithMainText> displayerStream(HDT_RecordWithMainText displayed)
  {
    Stream<HDT_RecordWithMainText> members = displayed.hasHub() ? displayed.getHub().getSpokes() : Stream.of(displayed);

    return members.flatMap(displayedAtIndex::getForwardStream).distinct().filter(Predicate.not(mainText ->
    {
      HDT_RecordWithMainText record = mainText.getRecord();
      return HDT_Record.isEmpty(record, false) || (record.getMainText() != mainText);

    })).map(displayerText -> displayerText.getRecord().mainSpoke());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a stream of the {@link HDT_RecordWithMainText} records having the provided record as a key work.
   *
   * @param record Key work record
   * @param mainSpokes a boolean flag indicating whether to return all key work mentioners or just main spokes
   * @return a stream of {@link HDT_RecordWithMainText} objects; an empty stream if the input record is not found in the keyWorkIndex
   */
  public Stream<HDT_RecordWithMainText> keyWorkMentionerStream(HDT_RecordWithAuthors<? extends RecordAuthors> record, boolean mainSpokes)
  {
    Stream<HDT_RecordWithMainText> stream = keyWorkIndex.get(record).stream();

    return mainSpokes ?
      stream.map(HDT_RecordWithMainText::mainSpoke).distinct()
    :
      stream;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public <HDT_MT extends HDT_RecordWithMainText> Stream<HDT_MT> keyWorkMentionerStream(HDT_RecordWithAuthors<? extends RecordAuthors> record, Class<HDT_MT> klazz)
  {
    return keyWorkIndex.get(record).stream().filter(recordWMT -> recordWMT.getClass() == klazz).map(klazz::cast);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Stream<HDT_RecordWithMainText> keyWorkMentionerStream(HDT_RecordWithAuthors<? extends RecordAuthors> record, RecordType mentionerType)
  {
    return keyWorkIndex.get(record).stream().filter(recordWMT -> recordWMT.getType() == mentionerType);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public HDT_Folder getImportFolderForWorkType(WorkTypeEnum workTypeEnum)
  {
    return switch (workTypeEnum)
    {
      case wtBook,
           wtChapter -> booksFolder;
      case wtPaper   -> papersFolder;
      case wtThesis  -> prefs.getBoolean(PrefKey.THESIS_FOLDER_IS_BOOKS, false) ? booksFolder : papersFolder;
      default        -> miscFilesFolder;
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void checkUniqueSpecialFolder(HDT_Folder target, String name) throws HyperDataException
  {
    if (specialFolders().filter(f -> f == target).count() > 1)
      throw new HyperDataException("The " + name + " folder is assigned to multiple incompatible roles.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a <code>Stream</code> of the "special folders", i.e., folders with a pre-defined function that every
   * database must have.
   * @return The return value just described
   */
  Stream<HDT_Folder> specialFolders()
  {
    return Stream.of(xmlFolder, picturesFolder, booksFolder, papersFolder, resultsFolder, unenteredFolder, miscFilesFolder, topicalFolder);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void setSpecialFolder(String prefKey, HDT_Folder folder)
  {
    prefs.putInt(prefKey, folder.getID());

    switch (prefKey)
    {
      case FolderIDPrefKey.PICTURES   : picturesFolder  = folder; break;
      case FolderIDPrefKey.BOOKS      : booksFolder     = folder; break;
      case FolderIDPrefKey.PAPERS     : papersFolder    = folder; break;
      case FolderIDPrefKey.RESULTS    : resultsFolder   = folder; break;
      case FolderIDPrefKey.UNENTERED  : unenteredFolder = folder; break;
      case FolderIDPrefKey.MISC_FILES : miscFilesFolder = folder; break;
      case FolderIDPrefKey.TOPICAL    : topicalFolder   = folder; break;

      default                         : throw newAssertionError(59294);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public FilePath resolveExtFilePath(String url)
  {
    return (url != null) && url.startsWith(EXT_1) && (extPath() != null) ?
      extPath().resolve(FilenameUtils.separatorsToSystem(url.substring(7)))
    :
      null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

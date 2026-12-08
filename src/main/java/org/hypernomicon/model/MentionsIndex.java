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

import java.io.IOException;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.apache.commons.lang3.mutable.MutableBoolean;
import javafx.application.Platform;
import javafx.concurrent.Worker.State;

import org.hypernomicon.HyperTask;
import org.hypernomicon.model.Exceptions.CancelledTaskException;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.searchKeys.*;
import org.hypernomicon.model.unities.*;
import org.hypernomicon.util.BidiOneToManyRecordMap;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.view.mainText.MainTextUtil;

import static org.hypernomicon.App.*;
import static org.hypernomicon.Const.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.records.RecordType.*;
import static org.hypernomicon.model.unities.MainText.DisplayItemType.*;
import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.Util.*;

//---------------------------------------------------------------------------

class MentionsIndex
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final BidiOneToManyRecordMap mentionedInDescToMentioners   = new BidiOneToManyRecordMap(),
                                       mentionedAnywhereToMentioners = new BidiOneToManyRecordMap();
  private final Set<HDT_Record> removedRecords = ConcurrentHashMap.newKeySet();
  private final List<Runnable> ndxCompleteHandlers;
  private final List<String> strList = new ArrayList<>();
  private final List<List<String>> logRows = new ArrayList<>();
  private final boolean asynchronous;

  private HyperTask task = null;
  private String logFileName;

//---------------------------------------------------------------------------

  MentionsIndex(List<Runnable> ndxCompleteHandlers, boolean asynchronous)
  {
    this.ndxCompleteHandlers = ndxCompleteHandlers;
    this.asynchronous = asynchronous;
  }

//---------------------------------------------------------------------------

  boolean waitUntilRebuildIsDone() { return (asynchronous == false) || (isRebuilding() == false) || (task.runWithProgressDialog() == State.SUCCEEDED); }
  boolean isRebuilding()           { return (task != null) && task.threadIsAlive(); }
  void stopRebuild()               { if (isRebuilding()) task.cancelAndWait(); }

  /** The records worth scanning for mentions: every record but a hub, whose text is its members'
   *  own and whose mentions the maps credit to them anyway (see
   *  {@link BidiOneToManyRecordMap#addForward(HDT_Record, HDT_Record)}). */
  private static Stream<HDT_Record> potentialMentioners() { return db.allRecords().filter(record -> record.getType() != hdtHub); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void clear()
  {
    mentionedInDescToMentioners  .clear();
    mentionedAnywhereToMentioners.clear();
    removedRecords.clear();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void removeRecord(HDT_Record record)
  {
    if (isRebuilding())
    {
      startRebuild("");
      return;
    }

    mentionedInDescToMentioners  .removeItem(record);
    mentionedAnywhereToMentioners.removeItem(record);
    removedRecords.add(record);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  void updateMentioner(HDT_Record record)
  {
    if (removedRecords.contains(record))
      return;

    if (isRebuilding())
    {
      startRebuild("");
      return;
    }

    if (record.isUnitable())
    {
      HDT_RecordWithMainText uRecord = (HDT_RecordWithMainText) record;
      if (uRecord.hasHub())
      {
        uRecord.getHub().getSpokes().forEach(this::reindexMentioner);
        return;
      }
    }

    reindexMentioner(record);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void reindexMentioner(HDT_Record mentioner)
  {
    if (mentioner == null) return;

    strList.clear();

    mentioner.getAllStrings(strList, true, false, false);

    mentionedAnywhereToMentioners.removeReverseKey(mentioner);
    mentionedInDescToMentioners  .removeReverseKey(mentioner);

    strList.stream().map(KeywordLinkScanner::scan).forEach(linkList ->
    {
      logLinkList(mentioner, linkList);

      linkList.forEach(link ->
      {
        if (link.isSingle())
          reindexStringItemMentioner(link.getRecord(), mentioner);
        else
          link.recordStream().forEach(mentioned -> reindexStringItemMentioner(mentioned, mentioner));
      });
    });

    // An argument's "where made" works and a misc file's associated work are the structural
    // equivalent of key works for those record types, which are themselves excluded from having
    // key works (see MainText.typeHasKeyWorks). Register them as mentions so they surface in a
    // mentions search, just as key works do for the record types that support them.

    switch (mentioner.getType())
    {
      case hdtArgument :

        ((HDT_Argument) mentioner).works.forEach(work -> addMentionEverywhere(work, mentioner));
        break;

      case hdtMiscFile :

        nullSwitch(((HDT_MiscFile) mentioner).work.get(), work -> addMentionEverywhere(work, mentioner));
        break;

      default :
        break;
    }

    if (mentioner.hasMainText())
    {
      MainText mainText = ((HDT_RecordWithMainText) mentioner).getMainText();

      for (MainTextUtil.EmbeddedFileTag tag : MainTextUtil.findEmbeddedFileTags(mainText.getHtml()))
      {
        if (tag.miscFile() != null)
          addMentionEverywhere(tag.miscFile(), mentioner);
      }

      String plainText = mainText.getPlain();

      if (strNotNullOrBlank(plainText))
      {
        List<KeywordLink> linkList = KeywordLinkScanner.scan(plainText);

        logLinkList(mentioner, linkList);

        linkList.forEach(link ->
        {
          if (link.isSingle())
            addMentionEverywhere(link.getRecord(), mentioner);
          else
            link.recordStream().forEach(mentioned -> addMentionEverywhere(mentioned, mentioner));
        });
      }

      mainText.displayItemsStream().forEach(displayItem ->
      {
        if (displayItem.type == diRecord)
          addMentionEverywhere(displayItem.record, mentioner);
        else if (displayItem.type == diKeyWorks)
          mainText.keyWorksStream().map(KeyWork::getRecord).forEach(keyWorkRecord -> addMentionEverywhere(keyWorkRecord, mentioner));
      });
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void addMentionEverywhere(HDT_Record mentioned, HDT_Record mentioner)
  {
    if (isSelfLink(mentioned, mentioner)) return;

    mentionedAnywhereToMentioners.addForward(mentioned, mentioner);
    mentionedInDescToMentioners  .addForward(mentioned, mentioner);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void reindexStringItemMentioner(HDT_Record mentioned, HDT_Record mentioner)
  {
    if (isSelfLink(mentioned, mentioner)) return;

    mentionedAnywhereToMentioners.addForward(mentioned, mentioner);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether a link from the mentioner's text to the mentioned record is the text naming its own
   * record, which is not a mention. The text's own records are the mentioner, the records united
   * with it and their hub (united records share one text), and the term of any concept among them
   * (a concept's definition and strings name its term, and a link to a term is a link to each of
   * its concepts). A term's own records include its concepts, since its strings name them.
   */
  private static boolean isSelfLink(HDT_Record mentioned, HDT_Record mentioner)
  {
    if ((mentioner.getType() == hdtTerm) && ((HDT_Term) mentioner).concepts.contains(mentioned))
      return true;

    HDT_Hub hub = mentioner.isUnitable() ? ((HDT_RecordWithMainText) mentioner).getHub() : null;

    if (hub == null)
      return (mentioned == mentioner) || isTermOfConcept(mentioned, mentioner);

    return (mentioned == hub) || hub.getSpokes().anyMatch(spoke -> (mentioned == spoke) || isTermOfConcept(mentioned, spoke));
  }

  private static boolean isTermOfConcept(HDT_Record term, HDT_Record concept) { return (concept.getType() == hdtConcept) && (((HDT_Concept) concept).term.get() == term); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void logLinkList(HDT_Record record, List<KeywordLink> linkList)
  {
    if (strNullOrBlank(logFileName)) return;

    if (logRows.isEmpty())
      logRows.add(List.of("Mentioner Type","Mentioner ID","Offset","Length","Search Key","Mentioned Type","Mentioned ID"));

    linkList.forEach(link ->
    {
      if (link.isSingle())
        logBinding(record, link, link.getBinding());
      else
        link.getAllBindings().forEach(binding -> logBinding(record, link, binding));
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void logBinding(HDT_Record record, KeywordLink link, KeywordBinding binding)
  {
    logRows.add(List.of
    (
      Tag.getTypeTagStr(record.getType()),
      String.valueOf(record.getID()),
      String.valueOf(link.getOffset()),
      String.valueOf(link.getLength()),
      binding.toString(),
      Tag.getTypeTagStr(binding.getRecord().getType()),
      String.valueOf(binding.getRecord().getID())
    ));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If asynchronous is true, the rebuild task will be started in its own thread. Otherwise,
   * the mentionsIndex is completely rebuilt in this thread before this function returns.
   * @param logFileName Name of file to log link generation to
   */
  void startRebuild(String logFileName)
  {
    if ((asynchronous == false) && strNotNullOrBlank(logFileName))
      throw new IllegalArgumentException("Test DB cannot log to a file.");

    logRows.clear();

    if (asynchronous)
    {
      startRebuildTask(logFileName);
      return;
    }

    clear();

    potentialMentioners().forEach(this::reindexMentioner);

    ndxCompleteHandlers.forEach(Runnable::run);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void startRebuildTask(String logFileName)
  {
    stopRebuild();

    task = new HyperTask("MentionsIndex", "The requested operation will be performed after indexing has completed...")
    {
      @Override protected void call() throws CancelledTaskException
      {
        clear();

        List<HDT_Record> mentioners = potentialMentioners().toList();  // A copy, since records can be created and deleted while the task runs

        totalCount = mentioners.size();

        MentionsIndex.this.logFileName = logFileName;

        try
        {
          for (HDT_Record record : mentioners)
          {
            incrementAndUpdateProgress(50);

            reindexMentioner(record);
          }
        }
        finally
        {
          MentionsIndex.this.logFileName = null;
        }

        if (strNotNullOrBlank(logFileName))
          writeLogFile(logFileName);
      }
    }

    .addDoneHandler(state ->
    {
      ui.updateMentionsProgress("", -1);

      ndxCompleteHandlers.forEach(Runnable::run);

    }).setShowDialogImmediately(true);

    task.progressProperty().addListener((ob, oldValue, newValue) -> Platform.runLater(() ->
    {
      if (task.isDone() == false)
        ui.updateMentionsProgress("Indexing:", (double)task.completedCount / (double)task.totalCount);
    }));

    task.startWithNewThread(true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  Set<HDT_Record> getMentionerSet(HDT_Record target, boolean descOnly)
  {
    return getMentionerSet(target, descOnly, new MutableBoolean(false));
  }

  Set<HDT_Record> getMentionerSet(HDT_Record target, boolean descOnly, MutableBoolean choseNotToWait)
  {
    choseNotToWait.setValue(waitUntilRebuildIsDone() == false);
    if (choseNotToWait.isTrue())
      return null;

    BidiOneToManyRecordMap map = descOnly ? mentionedInDescToMentioners : mentionedAnywhereToMentioners;

    Stream<HDT_Record> mentioners = map.getForwardStream(target);

    mentioners = switch(target.getType())
    {
      // A term's "mentioners" should include mentioners of its concepts.

      case hdtTerm    -> Stream.concat(mentioners, ((HDT_Term)target).concepts.stream().flatMap(map::getForwardStream));

      // A concept's mentioners include its term's: a link through the term's own key names the word,
      // not one of its meanings, so it counts as a link to every concept of the term (a concept's own
      // key links to that concept alone).

      case hdtConcept -> Stream.concat(mentioners, nullSwitch(((HDT_Concept)target).term.get(), Stream.<HDT_Record>empty(), map::getForwardStream));

      // Include mentioners of investigations as mentioners of the corresponding person

      case hdtPerson  -> Stream.concat(mentioners, ((HDT_Person)target).investigations.stream().flatMap(map::getForwardStream));

      default -> mentioners;
    };

    // The index holds no self-links, but the unions above can bring one back: a person whose
    // description names one of its investigations, or a concept whose definition names a sibling
    // through the sibling's own key (a link to a concept is a link to its term).

    return mentioners.filter(mentioner -> isSelfLink(target, mentioner) == false).collect(Collectors.toSet());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  boolean firstMentionsSecond(HDT_Record mentioner, HDT_Record target, boolean descOnly, MutableBoolean choseNotToWait)
  {
    return nullSwitch(getMentionerSet(target, descOnly, choseNotToWait), false, set -> set.contains(mentioner));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void writeLogFile(String logFileName)
  {
    FilePath dirPath = testDir().resolve(LINK_GEN_FOLDER_NAME);

    try
    {
      dirPath.createDirectories();
      writeCsvFile(dirPath.resolve(logFileName), logRows.stream().distinct());
    }
    catch (IOException e)
    {
      System.out.println("Unable to write log file: " + getThrowableMessage(e));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

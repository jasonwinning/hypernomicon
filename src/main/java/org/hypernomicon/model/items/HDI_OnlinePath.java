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

package org.hypernomicon.model.items;

import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.model.relations.RelationSet.RelationType.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.Util.*;

import java.util.List;

import org.hypernomicon.model.Exceptions.HDB_InternalError;
import org.hypernomicon.model.Exceptions.RelationCycleException;
import org.hypernomicon.model.HDI_Schema;
import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.*;
import org.hypernomicon.model.relations.HyperObjList;
import org.hypernomicon.model.relations.RelationSet.RelationType;
import org.hypernomicon.util.file.FilePath;

//---------------------------------------------------------------------------

public class HDI_OnlinePath extends HDI_OnlineBase<HDI_OfflinePath>
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private HyperPath hyperPath;
  private final RelationType relType;
  private final HDT_RecordWithPath recordWithPath;

//---------------------------------------------------------------------------

  public HDI_OnlinePath(HDI_Schema schema, HDT_RecordWithPath recordWithPath)
  {
    super(schema, recordWithPath);

    relType = schema.relType();
    this.recordWithPath = recordWithPath;
    initPath();
  }

//---------------------------------------------------------------------------

  private void initPath() { hyperPath = recordWithPath.getPath(); }

  @Override public void expire() { hyperPath.clear(); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void setFromOfflineValue(HDI_OfflinePath val, Tag tag) throws RelationCycleException
  {
    initPath();

    if (HyperPath.FOLDER_TAGS.contains(tag) == false)
    {
      if (hyperPath == null) return;
      if (hyperPath.isEmpty() && val.fileName.isEmpty()) return;

      // assignNameInternal unregisters the old path itself; unregistering it here first gives the old
      // path, which a folder record needs in order to re-key everything under it

      FilePath oldFilePath = hyperPath.unregisterCurrentPath();

      hyperPath.assignNameInternal(FilePath.of(val.fileName));
      hyperPath.rekeyDescendantsIfMoved(oldFilePath);

      return;
    }

    // This relation is the path's folder pointer, and changing it here does not update the registry. So
    // unregister the path while the relation still gives the old folder, and register it under the new
    // folder afterward

    FilePath oldFilePath = hyperPath == null ? null : hyperPath.unregisterCurrentPath();

    try
    {
      HyperObjList<HDT_Record, HDT_Record> objList = db.getObjectList(relType, recordWithPath, false);
      objList.clear();

      if (val.folderID > 0)
      {
        HDT_Folder folder = db.folders.getByID(val.folderID);
        if (folder != null)
        {
          objList.add(folder);
          objList.throwLastException();
        }
      }
    }
    finally
    {
      if (hyperPath != null)
      {
        hyperPath.registerCurrentPath();
        hyperPath.rekeyDescendantsIfMoved(oldFilePath);
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void resolvePointers() throws HDB_InternalError
  {
    if (relType == rtNone) return;

    db.resolvePointersByRelation(relType, recordWithPath);

    // The remainder of this method is for backwards compatibility with records XML version 1.0

    if ((relType != rtPictureFolderOfPerson) || hyperPath.isEmpty() || (hyperPath.parentFolder() != null)) return;

    // This has to be done after bringing records online because special folder IDs are loaded from the Settings file afterward

    HDI_OfflinePath offlinePath = new HDI_OfflinePath(getSchema(), recordWithPath.getRecordStateBackup());
    offlinePath.folderID = db.getPicturesFolder().getID();
    try { setFromOfflineValue(offlinePath, Tag.tagPictureFolder); } catch (RelationCycleException e) { throw newAssertionError(e); }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * {@inheritDoc}
   */
  @Override public void getStrings(List<String> list, Tag tag, boolean includeObjectNames, boolean engChar)
  {
    if (hyperPath.isEmpty())
      return;

    FilePath filename = hyperPath.getFileName();
    if (filename == null) return;

    String filenameStr = filename.getNameOnly().toString();

    if (strNotNullOrEmpty(filenameStr))
      list.add(engChar ? convertToEnglishChars(filenameStr) : filenameStr);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public String getResultTextForTag(Tag tag, boolean limitTo20Items)
  {
    if (hyperPath.isEmpty()) return "";

    switch (tag)
    {
      case tagFolder :

        if (hyperPath.filePath().isDirectory())
        {
          return hyperPath.getRecord() == db.getRootFolder() ?
            HyperPath.ROOT_PATH_STR
          :
            hyperPath.filePath().toDbRelativeStr();
        }

        // now it should fall through to tagParentFolder case

      case tagParentFolder : case tagPictureFolder :

        if (hyperPath.parentFolder() == null)
          return "";

        return hyperPath.parentFolder().getID() == ROOT_FOLDER_ID ?
          HyperPath.ROOT_PATH_STR
        :
          hyperPath.parentFolder().filePath().toDbRelativeStr();

      default :

        return hyperPath.getNameStr();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public void getToOfflineValue(HDI_OfflinePath val, Tag tag)
  {
    val.folderID = -1;
    val.fileName = "";

    if (hyperPath.isEmpty()) return;

    HDT_Folder parentFolder = hyperPath.parentFolder();

    if (parentFolder != null)
      val.folderID = parentFolder.getID();

    FilePath fileName = hyperPath.getFileName();

    if (fileName != null)
      val.fileName = fileName.getNameOnly().toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override public int getResultCount(Tag tag)
  {
    return HyperPath.FOLDER_TAGS.contains(tag) ?
      db.getObjectList(relType, recordWithPath, false).size()  // The root folder's path is not empty, but it has no parent folder
    :
      (hyperPath.isEmpty() ? 0 : 1);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * {@inheritDoc}
   * <p>
   * Only the path's folder is a record; the file name is text.
   */
  @Override public boolean resultIncludes(Tag tag, HDT_Record target)
  {
    return HyperPath.FOLDER_TAGS.contains(tag) && db.getObjectList(relType, recordWithPath, false).contains(target);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

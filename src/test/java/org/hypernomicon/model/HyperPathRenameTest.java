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

import static org.hypernomicon.model.records.RecordType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.nio.file.*;

import org.hypernomicon.model.items.HyperPath;
import org.hypernomicon.model.records.HDT_MiscFile;
import org.hypernomicon.util.file.FilePath;

import org.junit.jupiter.api.*;
import org.junit.jupiter.api.io.TempDir;

//---------------------------------------------------------------------------

/**
 * Tests for {@link HyperPath#renameFile}: renaming a file that is assigned to a record never
 * replaces another file or folder. (The unassigned case goes through
 * {@link FilePath#renameTo}, which {@code FilePathTest} covers.)
 */
class HyperPathRenameTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static TestHyperDB db;

//---------------------------------------------------------------------------

  @BeforeAll
  static void setUpOnce()
  {
    db = TestHyperDB.instance();
  }

//---------------------------------------------------------------------------

  @AfterAll
  static void tearDownOnce()
  {
    TestHyperDB.closeIfOpen();  // Leave no temporary root for the next test class
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Test
  void recordFile_refusesNameOfExistingFile(@TempDir Path root) throws Exception
  {
    db.closeAndOpen(FilePath.of(root));

    HDT_MiscFile miscFile = db.createNewBlankRecord(hdtMiscFile);
    miscFile.getPath().assign(db.getRootFolder(), FilePath.of("assigned.txt"));

    FilePath assignedFilePath = miscFile.filePath(),
             otherFilePath    = db.getRootPath("other.txt");

    Files.writeString(assignedFilePath.toPath(), "assigned content");
    Files.writeString(otherFilePath   .toPath(), "other content");

    assertFalse(HyperPath.getHyperPathSetForFilePath(assignedFilePath).isEmpty(), "The file must be assigned, so that the record branch runs");

    assertThrows(FileAlreadyExistsException.class, () -> HyperPath.renameFile(assignedFilePath, "other.txt"));

    assertEquals("assigned content", Files.readString(assignedFilePath.toPath()));
    assertEquals("other content"   , Files.readString(otherFilePath   .toPath()));
    assertEquals(assignedFilePath, miscFile.filePath(), "The record should keep its file");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

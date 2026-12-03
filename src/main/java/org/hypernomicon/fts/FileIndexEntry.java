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

package org.hypernomicon.fts;

import org.hypernomicon.util.json.JsonObj;

import static org.hypernomicon.util.Util.*;

//---------------------------------------------------------------------------

/**
 * Metadata for a single indexed file. Tracks the last-modified time, size,
 * and extraction status so the indexer can detect when a file needs reindexing
 * and skip files whose extraction previously failed. Immutable so that
 * {@code ConcurrentHashMap.put()} establishes a happens-before edge,
 * guaranteeing visibility of all fields to concurrent readers. Extensible
 * for future fields (page count, annotation count, etc.) via JSON defaults.
 * <p>
 * A {@code stale} entry was produced under an older indexing configuration
 * (schema version, analyzer, extraction pipeline). Its Lucene document remains
 * searchable, but the file is due for re-extraction; the flag makes the change
 * detection in {@code FullTextIndexer} treat the file as changed regardless of
 * mtime and size, and is persisted so an interrupted re-extraction pass resumes
 * where it left off instead of starting over.
 * <p>
 * {@code extractorKind} is the extractor that handled the file on its last attempt,
 * whatever the outcome; it decides whether an extractor upgrade makes the entry
 * stale. It is {@code null} when no extractor ran (an empty file), and such an
 * entry goes stale only with a change that affects every entry.
 */
record FileIndexEntry(long mtime, long size, IndexStatus status, ExtractorKind extractorKind, boolean stale)
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  enum IndexStatus
  {
    INDEXED,    // Text successfully extracted and added to Lucene
    FAILED,     // extractText() returned null: the extraction failed, or the extractor threw
    NO_TEXT,    // Extraction succeeded but returned blank (scanned/image-only PDFs)
    ABANDONED;  // Failed on two consecutive attempts with the file unchanged; no longer retried (resets to FAILED if the file changes)

    /** True for an extraction-failure status: {@link #FAILED} (will be retried) or {@link #ABANDONED}
     *  (retries exhausted). {@link #INDEXED} and {@link #NO_TEXT} are successes, not failures. */
    public boolean isFailedOrAbandoned() { return (this == FAILED) || (this == ABANDONED); }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  JsonObj toJson(String relativePath)
  {
    JsonObj obj = new JsonObj();
    obj.put("path", relativePath);
    obj.put("mtime", mtime);
    obj.put("size", size);

    if (status != IndexStatus.INDEXED)
      obj.put("status", status.name());

    if (extractorKind != null)
      obj.put("extractor", extractorKind.jsonName());

    if (stale)
      obj.put("stale", Boolean.TRUE);

    return obj;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Returns this entry marked as due for re-extraction. */
  FileIndexEntry asStale()
  {
    return stale ? this : new FileIndexEntry(mtime, size, status, extractorKind, true);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * @param inferExtractorKind the snapshot predates the recording of extractor kinds,
   *                           so the kind is inferred from the file's extension
   */
  static FileIndexEntry fromJson(JsonObj obj, boolean inferExtractorKind)
  {
    String statusStr = obj.getStr("status");
    IndexStatus status = nullSwitch(statusStr, IndexStatus.INDEXED, IndexStatus::valueOf);

    ExtractorKind extractorKind = inferExtractorKind ? ExtractorKind.inferFromPath(obj.getStrSafe("path")) : ExtractorKind.fromJsonName(obj.getStr("extractor"));

    return new FileIndexEntry(obj.getLong("mtime", 0L), obj.getLong("size", 0L), status, extractorKind, obj.getBoolean("stale", false));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

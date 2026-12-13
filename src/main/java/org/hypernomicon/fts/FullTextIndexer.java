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

import static org.hypernomicon.App.*;
import static org.hypernomicon.fts.FileIndexEntry.IndexStatus.*;
import static org.hypernomicon.model.HyperDB.*;
import static org.hypernomicon.util.MediaUtil.*;
import static org.hypernomicon.util.StringUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.Util.*;

import java.io.IOException;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.text.BreakIterator;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.*;
import java.util.logging.Level;
import java.util.logging.Logger;
import java.util.stream.Collectors;

import com.sun.management.OperatingSystemMXBean;

import org.apache.commons.io.FilenameUtils;

import org.apache.lucene.analysis.Analyzer;
import org.apache.lucene.analysis.LowerCaseFilter;
import org.apache.lucene.analysis.miscellaneous.ASCIIFoldingFilter;
import org.apache.lucene.analysis.standard.StandardTokenizer;
import org.apache.lucene.document.*;
import org.apache.lucene.index.*;
import org.apache.lucene.queries.spans.*;
import org.apache.lucene.queryparser.classic.ParseException;
import org.apache.lucene.queryparser.classic.QueryParser;
import org.apache.lucene.search.*;
import org.apache.lucene.search.uhighlight.*;
import org.apache.lucene.store.*;
import org.apache.lucene.util.BytesRef;

import org.apache.tika.Tika;
import org.apache.tika.io.TikaInputStream;
import org.apache.tika.metadata.Metadata;
import org.apache.tika.metadata.TikaCoreProperties;

import javafx.application.Platform;

import org.hypernomicon.HyperTask.HyperThread;
import org.hypernomicon.fts.FileIndexEntry.IndexStatus;
import org.hypernomicon.model.searchKeys.Keyword;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.file.RegistryAccessor;
import org.hypernomicon.util.file.deletion.FileDeletion;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

//---------------------------------------------------------------------------

/**
 * Core full-text indexer for the database. Receives filesystem events via
 * {@link #queueEvent}, extracts text from supported file types (PDFs via an
 * off-screen pdf.js extractor pool, everything else via Apache Tika), and
 * maintains a Lucene index for search.
 * <p>
 * Lifecycle: {@link #bringOnline} opens the Lucene index and makes it searchable;
 * {@link #startIndexing} launches the background indexing thread; {@link #close}
 * commits, saves metadata, and shuts down. The background thread handles
 * event processing, initial build, and periodic consistency checks.
 */
public class FullTextIndexer
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public record SearchResult(String path, float score, List<PageMatch> pageMatches, ScoreDoc scoreDoc)
  {
    public record PageMatch(int pageNumber, int startOffset, int endOffset, String snippet, float score, List<HitRange> hitRanges) {}

    public record HitRange(int start, int end) {}
  }

  public record SearchBatch(List<SearchResult> results, boolean hasMore) {}

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Mutually-exclusive lifecycle positions of the indexer.
   * <ul>
   *   <li>{@code CLOSED} : not online; nothing open, not queryable. Initial state.
   *   <li>{@code ONLINE_INDEXING_DISABLED} : Lucene index open and searchable, but
   *       no background indexing thread; existing contents are queryable, no new
   *       files are indexed.
   *   <li>{@code BUILDING} : background thread running the initial build.
   *   <li>{@code MAINTAINING} : initial build complete; background thread idle,
   *       awaiting filesystem events.
   *   <li>{@code INCREMENTAL_INDEXING} : background thread processing a batch of
   *       filesystem events after the initial build.
   * </ul>
   * Coarse conditions that span several states ({@link #isQueryable},
   * {@link #isIndexingEnabled}, {@link #isInitialBuildComplete}) are derived predicates,
   * not enum values.
   */
  public enum IndexerState { CLOSED, ONLINE_INDEXING_DISABLED, BUILDING, MAINTAINING, INCREMENTAL_INDEXING }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Bump when application-level indexing behavior changes that the auto-detected
   *  fields (analyzer class, Lucene version, Tika and pdf.js versions) cannot catch:
   *  custom tokenization, fuzzy search settings, text preprocessing, document field
   *  structure, a change to this application's own PDF extraction script that alters
   *  extracted text or page offsets, etc. A bump does not wipe the index; every
   *  existing entry is loaded as stale and re-extracted in place while the index
   *  stays searchable. An upgrade of Tika or of pdf.js needs no bump: it is detected,
   *  and only the entries that extractor produced go stale; a Lucene upgrade within the
   *  same major version makes nothing stale (see {@link IndexManifest}). */
  private static final int INDEX_SCHEMA_VERSION = 2;

  private static final Set<String> INDEXABLE_EXTENSIONS = Set.of
  (
    "pdf", "doc", "docx", "ppt", "pptx", "one", "epub", "html", "htm", "odt", "rtf", "txt", "srt", "vtt"
  );

  public static boolean isIndexableExtension(String ext)
  {
    return (ext != null) && INDEXABLE_EXTENSIONS.contains(ext.toLowerCase());
  }

  public record ExtractionResult(String text, int[] pageOffsets, int pageCount) {}

  private static final FieldType CONTENT_FIELD_TYPE;

  static
  {
    CONTENT_FIELD_TYPE = new FieldType();
    CONTENT_FIELD_TYPE.setIndexOptions(IndexOptions.DOCS_AND_FREQS_AND_POSITIONS_AND_OFFSETS);
    CONTENT_FIELD_TYPE.setTokenized(true);
    CONTENT_FIELD_TYPE.setStored(true);
    CONTENT_FIELD_TYPE.freeze();
  }

  private static final int MAX_TEXT_LENGTH              = -1,  // No limit
                           MAX_FILES_TO_SHOW_IN_STATS   = 500,
                           SIZE_STABILITY_RETRIES       = 5,

                           // Recycle each pdf.js extractor's Chromium process after this many extractions: its RSS
                           // creeps up across files (native allocator / V8 retention that pdf.destroy() does not
                           // return to the OS).

                           EXTRACTOR_RECYCLE_INTERVAL   = 250,

                           // The shortest passage the context pane shows from a OneNote section (see oneNotePassageBreaks)

                           ONENOTE_PASSAGE_MIN_LENGTH   = 150;

  private static final long COMMIT_INTERVAL_MS          = 30_000,
                            CONSISTENCY_INTERVAL_MS     = 300_000,
                            LARGE_FILE_THRESHOLD        = 50 * 1024 * 1024,  // 50 MB
                            MIN_EXTRACTION_INTERVAL_MS  = 20_000,
                            SIZE_STABILITY_DELAY_MS     = 500,

                            // Per-pool wait for in-flight workers to release the IndexWriter during shutdown.

                            POOL_DRAIN_TIMEOUT_MS       = 10_000,

                            // close() join budgets. The non-fast budget must exceed the background thread's
                            // worst-case shutdown drain (its finally block awaits both worker pools, each up
                            // to POOL_DRAIN_TIMEOUT_MS) plus a margin for the thread to exit, so a clean drain
                            // always completes the join before it fires and close() never operates the writer
                            // while the background thread is still alive. The fast budget is short because
                            // requestStop() already gave the thread a head start.

                            FAST_CLOSE_JOIN_MS          = 3_000,
                            CLOSE_JOIN_MS               = (2 * POOL_DRAIN_TIMEOUT_MS) + 5_000;

  private static final String LUCENE_DIR_NAME   = "lucene",
                              METADATA_FILENAME = "metadata.json",
                              MANIFEST_FILENAME = "index-manifest.json",

                              // Keys in the root of the metadata snapshot: the manifest its entries were built under,
                              // and the hash of the configuration that versions through 1.36.1 recorded there instead

                              BUILT_UNDER_KEY        = "builtUnder",
                              LEGACY_CONFIG_HASH_KEY = "configHash",

                              // Follows the name of a zero-byte file in the statistics list of files without extractable text

                              EMPTY_FILE_SUFFIX = " (empty file)",

                              // Ends each warning Tika's OneNote parser records when it gives up on a section's
                              // structure and falls back to a string dump of its own, and the warning it records
                              // when its walk of the structure stops partway and it keeps the text read until then

                              ONENOTE_STRING_DUMP_WARNING_ENDING    = "falling back to legacy text dump",
                              ONENOTE_PARTIAL_OUTPUT_WARNING_ENDING = "output is partial";

  private static final Object TIKA_LOCK = new Object();

  private static volatile Tika sharedTika;

  private final LinkedBlockingQueue<IndexEvent> eventQueue = new LinkedBlockingQueue<>();

  /** Paths with a CREATE or MODIFY event currently in the queue or being
   *  processed. Used to drop duplicate events before they reach the queue, so
   *  a burst of filesystem events from a single save (cloud sync metadata
   *  touches, Windows save patterns that produce DELETE+CREATE, etc.)
   *  coalesces to one extraction. A path enters the set when {@link #queueEvent}
   *  first sees it and leaves when {@link #processEvent} finishes handling it. */
  private final Set<String> inFlightPaths = ConcurrentHashMap.newKeySet();

  /** Per-path timestamp of the most recent extraction start. Used to rate-limit
   *  re-extraction of the same file to at most once per
   *  {@link #MIN_EXTRACTION_INTERVAL_MS}. Files being modified continuously
   *  (stress tests, unusual workflows) will still be re-indexed, just not more
   *  often than the interval allows; any staleness is bounded by it. */
  private final Map<String, Long> lastExtractionStart = new ConcurrentHashMap<>();

  /** Tracks per-file indexing state (mtime, size, extraction status, staleness)
   *  for build resumption and change detection. When a build is interrupted, the
   *  next startup loads this map from {@code metadata.json} and skips files whose
   *  mtime and size are unchanged and that are not stale from a configuration
   *  change, avoiding redundant text extraction.
   *  <p>
   *  This is intentionally separate from the Lucene index. Lucene stores
   *  searchable content; this map stores filesystem identity for O(1) change
   *  detection. Storing mtime/size as Lucene stored fields instead would
   *  require a per-file term lookup on startup to reconstruct the same map,
   *  versus a single JSON deserialize into a HashMap.
   *  @see #writeMetadataSnapshot(String)
   *  @see #loadMetadata(IndexManifest) */
  private final ConcurrentHashMap<String, FileIndexEntry> metadataMap = new ConcurrentHashMap<>();

  /** In-session skip set for files that failed extraction. Populated from
   *  {@link #metadataMap} NO_TEXT and ABANDONED entries on startup by {@link #loadMetadata(IndexManifest)};
   *  FAILED entries are deliberately excluded so they get a retry during the
   *  initial build. Also populated during the current session when extraction
   *  fails. Cleared for a file on CREATE or MODIFY events. */
  private final Set<String> extractionFailures = ConcurrentHashMap.newKeySet();

  private RegistryAccessor registry;
  private Predicate<FilePath> protectedFiles;
  private IndexManifest currentManifest;
  private Tika tika;
  private Directory luceneDir;
  private IndexWriter writer;
  private SearcherManager searcherMgr;
  private Analyzer analyzer;
  private HyperThread backgroundThread;
  private FilePath dbRoot, indexDir, manifestPath, xmlFolder;
  private volatile int threadCount;
  private long lastCommitTime, lastConsistencyTime;

  /** Pool of off-screen pdf.js extractor instances; each holds a Chromium
   *  process. Lazily created by {@link #initPdfJSExtractorPool} on first PDF
   *  extraction (synchronized) and destroyed by {@link #disposePdfJSExtractorPool}
   *  whenever a discrete batch of PDF work ends (initial-build completion, a
   *  drained incremental burst, a finished retry pass) and finally from
   *  {@link #close}. Volatile because the
   *  field is published from a synchronized init and read unsynchronized from
   *  workers; {@link #extractViaPdfJS} snapshots the reference at method entry
   *  so a dispose-during-extraction race (close() can dispose the pool while a
   *  worker is still parked in an extraction) disposes the held extractor
   *  locally rather than offering it to a nulled-out queue. */
  private volatile LinkedBlockingQueue<PDFJSTextExtractor> pdfJSExtractorPool;

  /** Every pdf.js extractor created via {@link #createExtractor()} that has not yet been disposed,
   *  including those currently checked out by a worker (and therefore absent from {@link #pdfJSExtractorPool}).
   *  Lets shutdown reach in-flight extractors to {@code abort()} them, so a worker parked on extraction
   *  releases its {@code Browser} before {@code BrowserEngine.shutdown()} runs. */
  private final Set<PDFJSTextExtractor> liveExtractors = ConcurrentHashMap.newKeySet();

  private volatile ExecutorService buildWorkerPool, buildLargeFileExecutor;
  private volatile ScheduledExecutorService buildProgressReporter;
  private volatile Runnable statusListener;
  private volatile List<PathMatcher> excludedFileMasks = List.of();
  private volatile List<String> excludedPaths = List.of();
  private volatile String excludedFileMasksStr = "",
                          exclusionsReadError = null;  // Why the exclusions file could not be read, or null if it was read or there is none
  private volatile IndexerState state = IndexerState.CLOSED;
  private volatile boolean stopRequested, rebuildRequested, retryFailedRequested;
  private volatile int buildTotalFiles, buildProcessedFiles;

  /** The last query counted per file, rewritten for the index reader it was counted against;
   *  see {@link #countingQuery}. */
  private volatile CountingQuery lastCountingQuery;

  /** Overrides {@link #INDEX_SCHEMA_VERSION} in {@link #bringOnline} so tests can
   *  simulate a configuration change between sessions. Null in production. */
  private volatile Integer schemaVersionForTesting;

  /** Overrides the detected extractor versions in {@link #bringOnline} so tests can
   *  simulate an upgrade of one extractor between sessions. Empty in production. */
  private final Map<ExtractorKind, String> extractorVersionsForTesting = new ConcurrentHashMap<>();

  /** Overrides {@link #INDEXABLE_EXTENSIONS} for {@link #bringOnline} and {@link #isIndexable}
   *  so tests can change the set of indexable file types between sessions. Null in production. */
  private volatile Set<String> indexableExtensionsForTesting;

  /** Makes {@link #isInTestRunnerFolder} answer as in a debugging session, so tests can see the
   *  in-app test runners' folders reserved. False in production. */
  private volatile boolean testRunnerFoldersReservedForTesting;

  /** Stands in for Tika in {@link #extractText} so tests can give the indexer an extractor
   *  that throws, as a parser can on some files. Null in production. */
  private volatile Function<FilePath, ExtractionResult> tikaStandInForTesting;

//---------------------------------------------------------------------------

  public int getIndexedFileCount()                 { return metadataMap.size(); }
  public int getBuildTotalFiles()                  { return buildTotalFiles; }
  public int getBuildProcessedFiles()              { return buildProcessedFiles; }
  public IndexerState getState()                   { return state; }
  public int getQueueSize()                        { return eventQueue.size(); }
  public Analyzer getAnalyzer()                    { return analyzer; }
  public void setStatusListener(Runnable listener) { this.statusListener = listener; }
  void setSchemaVersionForTesting(Integer version) { assertThatThisIsUnitTestThread(); schemaVersionForTesting = version; }

  void setExtractorVersionForTesting(ExtractorKind kind, String version) { assertThatThisIsUnitTestThread(); extractorVersionsForTesting.put(kind, version); }

  void setIndexableExtensionsForTesting(Set<String> extensions) { assertThatThisIsUnitTestThread(); indexableExtensionsForTesting = extensions; }

  void setTikaStandInForTesting(Function<FilePath, ExtractionResult> standIn) { assertThatThisIsUnitTestThread(); tikaStandInForTesting = standIn; }

  void setTestRunnerFoldersReservedForTesting(boolean reserved) { assertThatThisIsUnitTestThread(); testRunnerFoldersReservedForTesting = reserved; }

  private Set<String> indexableExtensions() { return nullSwitch(indexableExtensionsForTesting, INDEXABLE_EXTENSIONS); }

  private boolean hasIndexableExtension(String path) { return indexableExtensions().contains(FilenameUtils.getExtension(path).toLowerCase()); }

  private static boolean isOneNoteSection(String relPath) { return "one".equalsIgnoreCase(FilenameUtils.getExtension(relPath)); }

  /** Whether the Lucene index is open and searchable; true in every state except {@code CLOSED}. */
  public boolean isQueryable()                     { return state != IndexerState.CLOSED; }

  /** Whether the background indexing thread is active (building, maintaining, or processing events). */
  public boolean isIndexingEnabled()               { return (state == IndexerState.BUILDING) || (state == IndexerState.MAINTAINING) || (state == IndexerState.INCREMENTAL_INDEXING); }

  /** Whether the initial build has finished. */
  private boolean isInitialBuildComplete()         { return (state == IndexerState.MAINTAINING) || (state == IndexerState.INCREMENTAL_INDEXING); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the given file has been successfully indexed and has searchable content.
   * Returns false for files the indexer tracks but has no content for (extraction
   * failed, was abandoned, or yielded no text) and whenever the index is not queryable.
   */
  public boolean isFileIndexed(FilePath filePath)
  {
    if ((isQueryable() == false) || (dbRoot == null)) return false;

    return nullSwitch(metadataMap.get(relativePath(filePath)), false, entry -> entry.status() == INDEXED);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns a formatted string of index statistics for display.
   */
  public String getStatistics()
  {
    int total = 0, indexed = 0, noText = 0, emptyFiles = 0, failed = 0, abandoned = 0, stale = 0;

    List<String> failedFiles = new ArrayList<>(), abandonedFiles = new ArrayList<>(), noTextFiles = new ArrayList<>();

    for (Map.Entry<String, FileIndexEntry> mapEntry : metadataMap.entrySet())
    {
      total++;

      if (mapEntry.getValue().stale())
        stale++;

      switch (mapEntry.getValue().status())
      {
        case INDEXED   -> indexed++;

        case NO_TEXT   ->
        {
          noText++;

          // The size is the one recorded when the file was indexed, so it says why the file
          // had no text at that time; a zero-byte file is never passed to an extractor

          if (mapEntry.getValue().size() == 0)
          {
            emptyFiles++;
            noTextFiles.add(mapEntry.getKey() + EMPTY_FILE_SUFFIX);
          }
          else
            noTextFiles.add(mapEntry.getKey());
        }

        case FAILED    -> { failed++;    failedFiles   .add(mapEntry.getKey()); }
        case ABANDONED -> { abandoned++; abandonedFiles.add(mapEntry.getKey()); }
      }
    }

    long indexSizeBytes = 0;

    if (indexDir != null)
    {
      try (var stream = Files.walk(indexDir.toPath()))
      {
        indexSizeBytes = stream
          .filter(Files::isRegularFile)
          .mapToLong(p -> { try { return Files.size(p); } catch (IOException e) { return 0; } })
          .sum();
      }
      catch (IOException e) { /* ignore */ }
    }

    String sizeStr = formatFileSize(indexSizeBytes, true, 1);

    StringBuilder sb = new StringBuilder();

    sb.append("Index directory: ").append(indexDir).append('\n')
      .append("Total files tracked: ").append(total).append('\n')
      .append("Successfully indexed: ").append(indexed).append('\n')
      .append("No extractable text: ").append(noText);

    if (emptyFiles > 0)
      sb.append(" (empty files: ").append(emptyFiles).append(')');

    sb.append('\n')
      .append("Failed: ").append(failed).append('\n')
      .append("Abandoned (repeatedly failed): ").append(abandoned).append('\n');

    if (stale > 0)
      sb.append("Awaiting re-extraction after configuration change: ").append(stale).append('\n');

    sb.append("Index size on disk: ").append(sizeStr);

    appendFileList(sb, "Failed files"                  , failedFiles   );
    appendFileList(sb, "Abandoned files"               , abandonedFiles);
    appendFileList(sb, "Files without extractable text", noTextFiles   );

    return sb.toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Appends a sorted, size-limited list of relative file paths to {@code sb} under a header.
   *  Does nothing if {@code files} is empty. */
  private static void appendFileList(StringBuilder sb, String label, List<String> files)
  {
    if (files.isEmpty()) return;

    files.sort(null);

    sb.append("\n\n").append(label).append(" (").append(files.size());

    if (files.size() > MAX_FILES_TO_SHOW_IN_STATS)
      sb.append(", showing first ").append(MAX_FILES_TO_SHOW_IN_STATS);

    sb.append("):");

    int shown = Math.min(files.size(), MAX_FILES_TO_SHOW_IN_STATS);

    for (int ndx = 0; ndx < shown; ndx++)
      sb.append("\n  ").append(files.get(ndx));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Request that the index be wiped and rebuilt from scratch. Safe to call
   * from any thread. The actual rebuild runs on the background indexer
   * thread (so writer/metadata mutations stay single-threaded); if the
   * background thread is currently mid-build or mid-event-processing, the
   * rebuild defers until it next reaches the top of its loop. Any in-flight
   * pdf.js extraction is aborted so an in-progress build winds down promptly
   * rather than waiting out the per-file extraction timeout first.
   */
  public void rebuildIndex()
  {
    if (isIndexingEnabled() == false) return;

    rebuildRequested = true;

    liveExtractors.forEach(PDFJSTextExtractor::abort);
  }

//---------------------------------------------------------------------------

  /** Performs the actual rebuild. Called from the background thread only, at the top
   *  of the background loop when no initial-build workers are active (a rebuild request
   *  makes any in-progress build bail out first), so in the normal case it has
   *  exclusive access to the writer and metadataMap and needs no locking (a worker
   *  that outlives the drain window in shutdownAndAwait is logged there). */
  private void performRebuild()
  {
    System.out.println("Full-text indexer: rebuilding index from scratch");

    state = IndexerState.BUILDING;
    metadataMap.clear();

    // Also reset the in-session skip set: a rebuild means every file gets a fresh attempt.
    // A leftover entry (e.g. from an extraction the rebuild request itself aborted) would
    // otherwise make processOneFile count that file as failed after it indexes cleanly.

    extractionFailures.clear();

    try
    {
      writer.deleteAll();
      writer.commit();
      writeMetadataSnapshot(buildMetadataJson());
    }
    catch (IOException e)
    {
      logThrowable(e);
    }

    fireStatusListener();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Request that every FAILED and ABANDONED entry be re-indexed from scratch.
   * Safe to call from any thread. The actual retry runs on the background
   * indexer thread (so writer/metadata mutations stay single-threaded); if the
   * background thread is currently mid-build or mid-event-processing, the retry
   * defers until it next reaches the top of its loop.
   * <p>
   * Returns the number of FAILED/ABANDONED entries observed at call time so the
   * caller can report it. The retry is only scheduled when indexing is enabled;
   * when it is not (the index is open but no background thread is running) the
   * count is still returned but no work is queued, so callers should check
   * {@link #isIndexingEnabled()} before relying on the retry actually happening.
   */
  public int retryFailed()
  {
    int count = (int) metadataMap.values().stream()
      .map(FileIndexEntry::status)
      .filter(IndexStatus::isFailedOrAbandoned)
      .count();

    if ((count > 0) && isIndexingEnabled())
      retryFailedRequested = true;

    return count;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Performs the actual retry. Called from the background thread only, so
   *  writer mutations and metadataMap mutations stay single-threaded. Each
   *  FAILED/ABANDONED entry is dropped from the metadata map and the in-session
   *  skip set, then re-indexed from scratch. Because {@link #markAsFailed}
   *  consults the prior entry (now absent) to decide FAILED vs ABANDONED, a file
   *  that fails again is recorded as FAILED, giving it a clean retry budget. */
  private void performRetryFailed()
  {
    List<String> toRetry = new ArrayList<>();

    for (Map.Entry<String, FileIndexEntry> mapEntry : metadataMap.entrySet())
      if (mapEntry.getValue().status().isFailedOrAbandoned())
        toRetry.add(mapEntry.getKey());

    if (toRetry.isEmpty()) return;

    System.out.println("Full-text indexer: retrying " + toRetry.size() + " failed/abandoned entr" + (toRetry.size() == 1 ? "y" : "ies"));

    for (String relPath : toRetry)
    {
      if (stopRequested || rebuildRequested) break;

      metadataMap.remove(relPath);
      extractionFailures.remove(relPath);

      FilePath filePath = dbRoot.resolve(relPath);

      // A failed/abandoned entry whose file no longer exists (or is no longer
      // indexable) is simply dropped: removing it above already cleans it up.

      if (filePath.exists() && isIndexable(filePath))
      {
        try { indexFile(filePath); }
        catch (IOException e)
        {
          System.out.println("Full-text indexer: error retrying " + filePath + ": " + getThrowableMessage(e));
        }
      }
    }

    // This was a discrete batch of PDF-capable work; release the lazily-created
    // extractor pool so a single retry doesn't leave a Chromium process resident,
    // matching what the initial build and the incremental path do on completion.

    disposePdfJSExtractorPool();

    commitAndSave();
    fireStatusListener();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void queueEvent(IndexEvent event)
  {
    if (isIndexingEnabled() == false) return;

    // Dedupe CREATE and MODIFY events for the same path while one is already
    // queued or in-flight. Cloud sync services commonly fire multiple events
    // for a single logical save (upload state + xattr update + placeholder
    // hydration + etc.), and Windows save patterns produce DELETE+CREATE
    // cycles that look like fresh files but are really the same content.
    // Only the first event needs to trigger work; the rest would just
    // re-extract the same file.

    IndexEvent.Kind kind = event.kind();

    if ((kind == IndexEvent.Kind.MODIFY) || (kind == IndexEvent.Kind.CREATE))
      if (inFlightPaths.add(relativePath(event.newPath())) == false)
        return;

    eventQueue.add(event);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Bring the indexer online: open the Lucene index and make it searchable. This
   * does the unconditional setup (schema housekeeping, Lucene open, metadata load,
   * purge of entries no longer indexable) and leaves the indexer in
   * {@code ONLINE_INDEXING_DISABLED}. To start active background indexing, the
   * caller then invokes {@link #startIndexing}; if it does not, the existing index
   * contents stay searchable but no new files are indexed.
   *
   * @param dbRoot         the database root folder
   * @param indexDir       the index storage directory
   * @param registry       the file path registry for iterating database files
   * @param protectedFiles which files the database protects, such as its .hdb file and its lock
   *                       and message files; a listing reports them as reserved
   */
  public void bringOnline(FilePath dbRoot, FilePath indexDir, RegistryAccessor registry, Predicate<FilePath> protectedFiles) throws IOException
  {
    this.dbRoot = dbRoot;
    this.indexDir = indexDir;
    this.registry = registry;
    this.protectedFiles = protectedFiles;

    // The XML folder holds files reserved for the database, which are never indexed; it is always
    // this folder under the root, as the database resolves it, so the indexer works it out itself

    xmlFolder = dbRoot.resolve(DEFAULT_XML_PATH);

    FilePath lucenePath = indexDir.resolve(LUCENE_DIR_NAME);
    Files.createDirectories(lucenePath.toPath());

    manifestPath = indexDir.resolve(MANIFEST_FILENAME);
    FilePath metadataPath = indexDir.resolve(METADATA_FILENAME);

    // Schema versioning: detect config changes. A change does not wipe the index;
    // staleness is per file, worked out in loadMetadata from the manifest recorded
    // in the metadata snapshot. Existing entries stay searchable while each stale
    // file is re-extracted in place, and because the per-file flags are persisted
    // with the metadata, an interrupted re-extraction pass resumes where it left off.

    Integer versionOverride = schemaVersionForTesting;
    currentManifest = IndexManifest.computeCurrent(indexableExtensions(), versionOverride != null ? versionOverride : INDEX_SCHEMA_VERSION);

    for (Map.Entry<ExtractorKind, String> override : extractorVersionsForTesting.entrySet())
      currentManifest = currentManifest.withExtractorVersion(override.getKey(), override.getValue());

    // Read the manifest file before it is overwritten further down: loadMetadata needs
    // it to interpret a snapshot from a version that did not record the manifest there

    IndexManifest storedManifest = IndexManifest.loadFrom(manifestPath);

    // Metadata/Lucene mismatch rule: if one exists without the other, wipe both

    boolean lucenePopulated = isLucenePopulated(lucenePath),
            metadataExists = metadataPath.exists();

    if (lucenePopulated != metadataExists)
    {
      System.out.println("Full-text indexer: metadata/Lucene mismatch (metadata=" + metadataExists
        + ", lucene=" + lucenePopulated + "); wiping both");

      FileDeletion.ofDirContentsOnly(lucenePath  ).nonInteractiveLogErrors().execute();
      FileDeletion.ofFile           (metadataPath).nonInteractiveLogErrors().execute();

      Files.createDirectories(lucenePath.toPath());
    }

    Logger.getLogger("org.apache.lucene.internal.vectorization.VectorizationProvider").setLevel(Level.SEVERE);

    // Custom analyzer: StandardTokenizer + LowerCaseFilter + ASCIIFoldingFilter, no stop
    // word removal. ASCIIFoldingFilter folds diacritics to ASCII so search is accent
    // insensitive (e.g., "Dupre" matches "Dupré"). Stop words are deliberately omitted:
    // they caused phrase searches to silently match wrong results (e.g., "was born of a
    // woman" matching "born to a woman" because "was", "of", "a", "to" were all removed).

    analyzer = createAnalyzer();
    luceneDir = FSDirectory.open(lucenePath.toPath());

    IndexWriterConfig config = new IndexWriterConfig(analyzer);
    config.setOpenMode(IndexWriterConfig.OpenMode.CREATE_OR_APPEND);

    try
    {
      writer = new IndexWriter(luceneDir, config);
    }
    catch (IndexFormatTooOldException e)
    {
      // Segments written by a Lucene version too old for this one to read (a
      // multi-major-version jump). In-place re-extraction is impossible because the
      // existing index cannot even be opened, so fall back to a full wipe-and-rebuild.

      System.out.println("Full-text indexer: index format too old to read (" + getThrowableMessage(e) + "); wiping and rebuilding from scratch");

      luceneDir.close();

      FileDeletion.ofDirContentsOnly(lucenePath  ).nonInteractiveLogErrors().execute();
      FileDeletion.ofFile           (metadataPath).nonInteractiveLogErrors().execute();

      Files.createDirectories(lucenePath.toPath());

      luceneDir = FSDirectory.open(lucenePath.toPath());

      // An IndexWriterConfig instance can only be used once

      IndexWriterConfig retryConfig = new IndexWriterConfig(analyzer);
      retryConfig.setOpenMode(IndexWriterConfig.OpenMode.CREATE_OR_APPEND);
      writer = new IndexWriter(luceneDir, retryConfig);
    }

    searcherMgr = new SearcherManager(writer, null);

    IndexSearcher.setMaxClauseCount(8192);

    System.out.println("Full-text indexer: index directory = " + indexDir);

    loadMetadata(storedManifest);

    // Write the manifest only now. It is a record of the configuration this index
    // directory last saw; staleness decisions are driven by the manifest inside the
    // metadata snapshot, not by this file. The one exception is a snapshot from a
    // version that did not record the manifest there, which loadMetadata interprets
    // with the help of this file and then rewrites in the current form. Overwriting
    // the file before that rewrite would leave a session that ends early with a
    // snapshot nothing can interpret any more, and so with every entry stale.

    currentManifest.saveTo(manifestPath);

    loadExclusions();
    purgeEntriesNoLongerIndexable();

    state = IndexerState.ONLINE_INDEXING_DISABLED;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Deletes the derived index content (Lucene directory, metadata, manifest) from
   * {@code indexDir}, sparing everything else the directory holds: {@code exclusions.json}
   * is user-authored configuration (excluded folders and file masks) that should survive
   * a disable/re-enable round trip, and other components keep their own files there
   * (e.g. {@code sketch.json}). Deletion failures are logged so leftover index files
   * don't read as corruption at the next startup. Call only when the index is not open.
   */
  public static void deleteIndexContents(FilePath indexDir)
  {
    FileDeletion.ofDirWithContents(indexDir.resolve(LUCENE_DIR_NAME  )).nonInteractiveLogErrors().execute();
    FileDeletion.ofFile           (indexDir.resolve(METADATA_FILENAME)).nonInteractiveLogErrors().execute();
    FileDeletion.ofFile           (indexDir.resolve(MANIFEST_FILENAME)).nonInteractiveLogErrors().execute();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Start active background indexing. Launches the background thread, which obtains
   * Tika (building it in the first session), runs the initial build, and then processes
   * filesystem events.
   * Transitions the indexer from {@code ONLINE_INDEXING_DISABLED} to {@code BUILDING};
   * must be called after {@link #bringOnline}.
   *
   * @param threadCount number of worker threads for the initial build; -1 for automatic, 0 or 1 for single-threaded
   */
  public void startIndexing(int threadCount)
  {
    this.threadCount = threadCount;

    stopRequested = false;
    lastCommitTime = System.currentTimeMillis();
    lastConsistencyTime = lastCommitTime;

    state = IndexerState.BUILDING;

    backgroundThread = new HyperThread("FullTextIndex", this::backgroundLoop).asDaemon().atPriority(Thread.MIN_PRIORITY);
    backgroundThread.start();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Close the indexer, join all threads, and release all resources.
   *
   * <p>If {@link #requestStop()} was called beforehand (two-phase shutdown),
   * takes a fast path: shorter join timeout, {@code writer.rollback()} instead
   * of commit, no metadata save. This loses at most ~30 seconds of work (one
   * commit interval); the next startup recaptures it via the mtime check.
   * {@code rollback()} leaves the index in a clean state at the last committed
   * point, so no Lucene crash recovery is needed.</p>
   *
   * <p>If called directly (no prior {@code requestStop()}), performs a full
   * {@code writer.commit()} and {@code writeMetadataSnapshot()} so nothing is lost.</p>
   *
   * <p>Safe to call in any state: building/maintaining, online with indexing
   * disabled (resources open but no background thread), or already closed. All
   * fields are null-checked.</p>
   *
   * @see #requestStop()
   */
  public void close()
  {
    boolean fast = stopRequested;
    stopRequested = true;

    // Unblock any worker parked in a pdf.js extraction so it returns and releases its Browser before
    // the join below (and any later BrowserEngine.shutdown). requestStop() already does this on the
    // two-phase app-shutdown path; repeating it here also covers a direct close() (e.g. database switch).

    liveExtractors.forEach(PDFJSTextExtractor::abort);

    // Signal multi-threaded build executors to stop. Workers check the
    // stopRequested flag and exit within one file-processing cycle. Use shutdown()
    // (not shutdownNow()) to avoid interrupting threads mid-Lucene-write;
    // ClosedByInterruptException on NIO channels puts the IndexWriter into
    // an unrecoverable state.

    if (buildProgressReporter  != null) { buildProgressReporter .shutdown(); buildProgressReporter = null; }
    if (buildWorkerPool        != null)   buildWorkerPool       .shutdown();
    if (buildLargeFileExecutor != null)   buildLargeFileExecutor.shutdown();

    // Join the background thread, which awaits worker termination in its finally block
    // before returning. The non-fast join budget exceeds that block's worst-case drain,
    // so a clean shutdown finishes the join before it fires; only then is it safe to
    // operate the IndexWriter below, with no thread still writing to it.

    if (backgroundThread != null)
    {
      eventQueue.add(IndexEvent.shutdown());

      try { backgroundThread.join(fast ? FAST_CLOSE_JOIN_MS : CLOSE_JOIN_MS); }
      catch (InterruptedException e) { Thread.currentThread().interrupt(); }

      // If the thread is still alive, a worker is stuck past the drain window. The writer
      // commit/close below would then run concurrently with the background thread; this is
      // why commitAndSave() no-ops once stopRequested is set (so the background thread is
      // not committing here). Log the case so the rare stuck worker is visible.

      if (backgroundThread.isAlive())
        System.out.println("Full-text indexer: background thread still alive after "
          + (fast ? FAST_CLOSE_JOIN_MS : CLOSE_JOIN_MS) + "ms join; proceeding with teardown");

      backgroundThread = null;
    }

    buildWorkerPool = null;
    buildLargeFileExecutor = null;

    // Transition to CLOSED only after the background thread has been joined.
    // The BG thread also writes `state` (initialBuild, drainAndProcessEvents,
    // performRebuild); setting CLOSED before the join would race with those
    // writes and could leave a stale non-CLOSED state after close() returns.
    // stopRequested, set above, is the actual signal the BG thread and workers
    // obey, so shutdown does not depend on this write happening early.

    state = IndexerState.CLOSED;

    try
    {
      if (writer != null)
      {
        if (fast)
        {
          // Fast path: discard uncommitted changes and close the writer.
          // The index remains clean at the last committed point. Lost work
          // (at most one commit interval) is recaptured on next startup.

          writer.rollback();
        }
        else
        {
          try
          {
            writer.commit();
            writeMetadataSnapshot(buildMetadataJson());
          }
          finally
          {
            writer.close();
          }
        }

        writer = null;
      }

      if (searcherMgr != null) { searcherMgr.close(); searcherMgr = null; }
      if (luceneDir   != null) { luceneDir  .close(); luceneDir   = null; }
    }
    catch (IOException e)
    {
      logThrowable(e);
    }

    analyzer = null;
    tika     = null;

    disposePdfJSExtractorPool();

    currentManifest = null;
    manifestPath    = null;

    metadataMap       .clear();
    eventQueue        .clear();
    extractionFailures.clear();

    fireStatusListener();

    statusListener = null;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Signal the indexer to stop processing without waiting for threads to finish
   * or closing resources. Call this early in the shutdown sequence so the indexer
   * stops doing work while other shutdown steps proceed; call {@link #close} later
   * to join threads and close the IndexWriter.
   *
   * <p>Sets the {@code stopRequested} flag so that {@code close()} takes the fast
   * path: shorter join timeout, {@code writer.rollback()} instead of
   * {@code writer.commit()}, and no {@code writeMetadataSnapshot()} call. This keeps
   * application shutdown responsive when a full rebuild is in progress. At most
   * ~30 seconds of indexed work (one commit interval) is lost; the next startup
   * recaptures it via the mtime check in {@code initialBuild()}.</p>
   */
  public void requestStop()
  {
    stopRequested = true;

    // Unblock any worker currently parked in a pdf.js extraction so it returns promptly, exits, and
    // releases its Browser instance. Otherwise the worker would wait out the full pdf.js extraction
    // timeout (PDFJSTextExtractor.extractionTimeoutSeconds(), user-settable, possibly unbounded),
    // holding that Browser (and its Chromium process) alive past the engine teardown
    // (BrowserEngine.shutdown) and delaying application exit.

    liveExtractors.forEach(PDFJSTextExtractor::abort);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The Tika instance that every indexer session in this process shares, built by the first
   * session's background thread. Construction takes seconds as of Tika 4: each parser that
   * detects encodings builds its own DefaultEncodingDetector, and each of those loads the
   * charset detection models again. Sharing spares each later session that cost (one starts
   * at every database switch). A session's worker threads already extract text through one
   * instance concurrently, and nothing changes its configuration once it is built, so
   * sessions can share it as well.
   */
  private static Tika getSharedTika()
  {
    if (sharedTika == null)
    {
      synchronized (TIKA_LOCK)
      {
        if (sharedTika == null)
        {
          Tika newTika = new Tika();
          newTika.setMaxStringLength(MAX_TEXT_LENGTH);
          sharedTika = newTika;
        }
      }
    }

    return sharedTika;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void backgroundLoop()
  {
    // Tika is obtained here rather than in startIndexing because startIndexing runs on
    // the FX thread while the database is loading, and the first session's call builds
    // the instance, which takes seconds (see getSharedTika). Only this thread and
    // the workers it starts ever extract text, and the loop must never run without a
    // Tika instance (extractText would return null and every file would be marked failed).

    tika = getSharedTika();

    // Until the first build attempt, each pass takes only the events already queued instead of
    // waiting up to a second for more, so a new session's build starts as soon as the queue is
    // empty. From then on the second-long poll paces the loop, which also spaces out further
    // attempts if a build ends incomplete.

    boolean buildAttempted = false;

    while (stopRequested == false)
    {
      try
      {
        if (rebuildRequested)
        {
          performRebuild();
          rebuildRequested = false;
        }

        // Run a requested retry only once the initial build is complete. During
        // BUILDING the build itself already re-attempts FAILED entries; the
        // pending flag fires afterward to pick up the ABANDONED ones too.

        if (retryFailedRequested && isInitialBuildComplete())
        {
          performRetryFailed();
          retryFailedRequested = false;
        }

        if ((drainAndProcessEvents(buildAttempted ? 1000 : 0) == false) && (isInitialBuildComplete() == false))
        {
          buildAttempted = true;
          initialBuild();
        }

        long now = System.currentTimeMillis();

        if (isInitialBuildComplete() && ((now - lastConsistencyTime) >= CONSISTENCY_INTERVAL_MS))
        {
          consistencyCheck();
          lastConsistencyTime = System.currentTimeMillis();
        }

        if ((now - lastCommitTime) >= COMMIT_INTERVAL_MS)
          commitAndSave();
      }
      catch (InterruptedException e)
      {
        Thread.currentThread().interrupt();
        break;
      }
      catch (Exception e)
      {
        System.out.println("Full-text indexer: background thread error");
        logThrowable(e);
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private boolean drainAndProcessEvents(long timeoutMs) throws IOException, InterruptedException
  {
    IndexEvent event = eventQueue.poll(timeoutMs, TimeUnit.MILLISECONDS);
    if (event == null) return false;

    // A stop has been requested. close() also enqueues a sentinel event to wake this poll, and is
    // concurrently closing the writer and searcherMgr. Don't process events or refresh the searcher
    // during shutdown: doing so races that teardown (the NPE / AlreadyClosedException seen on exit
    // while indexing). Returning lets backgroundLoop re-check stopRequested and exit the loop, so
    // close()'s join completes and the resources are torn down cleanly with no concurrent access.

    if (stopRequested) return false;

    // Reflect incremental indexing in the status display, but only when not in
    // the middle of the initial build. During BUILDING, events are still
    // processed (a deletion mid-build must still be honored) but the state
    // stays BUILDING so the status display keeps showing initial-build progress.

    boolean wasMaintaining = (state == IndexerState.MAINTAINING);

    if (wasMaintaining)
    {
      state = IndexerState.INCREMENTAL_INDEXING;
      fireStatusListener();
    }

    processEvent(event);

    List<IndexEvent> batch = new ArrayList<>();
    eventQueue.drainTo(batch);

    for (IndexEvent e : batch)
    {
      if (stopRequested) return false;  // bail out of a large backlog promptly once shutting down
      processEvent(e);
    }

    // Once a post-build incremental burst has drained, tear down the lazily-created
    // extractor pool so a single PDF event (e.g. a cloud-sync touch) does not leave a
    // Chromium process resident through idle. The initial build disposes the pool at
    // completion; the incremental path must do the same or the footprint never comes
    // back down. The pool is re-created on demand for the next PDF event. Guarded by
    // wasMaintaining so we never dispose mid-build (the worker threads still need it),
    // and by an empty queue so a multi-batch burst isn't disposed between batches.

    if (wasMaintaining && eventQueue.isEmpty())
      disposePdfJSExtractorPool();

    // Delay the transition back so the UI has time to show the animation

    if (wasMaintaining)
      Platform.runLater(() ->
      {
        if (state == IndexerState.INCREMENTAL_INDEXING)
          state = IndexerState.MAINTAINING;

        fireStatusListener();
      });

    // Snapshot and guard: if close() stopped waiting for this thread it may have already nulled (and
    // closed) searcherMgr. Skip the refresh during shutdown rather than dereference a torn-down field.

    SearcherManager mgr = searcherMgr;
    if ((stopRequested == false) && (mgr != null))
      mgr.maybeRefresh();

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void processEvent(IndexEvent event) throws IOException
  {
    switch (event.kind())
    {
      case CREATE, MODIFY ->
      {
        if (event.isDir()) return;

        FilePath filePath = event.newPath();
        String relPath = relativePath(filePath);

        try
        {
          indexWithMitigations(filePath, relPath);
        }
        finally
        {
          inFlightPaths.remove(relPath);
        }
      }

      case DELETE ->
      {
        if (event.isDir())
        {
          String prefix = relativePath(event.oldPath()) + '/';
          List<String> toRemove = metadataMap.keySet().stream().filter(key -> key.startsWith(prefix)).toList();

          for (String key : toRemove)
            removeFile(key);
        }
        else
        {
          String relPath = relativePath(event.oldPath());

          if (metadataMap.containsKey(relPath))
            removeFile(relPath);
        }
      }

      case MOVE ->
      {
        if (event.isDir())
        {
          String oldPrefix = relativePath(event.oldPath()) + '/',
                 newPrefix = relativePath(event.newPath()) + '/';

          Map<String, FileIndexEntry> toRename = new LinkedHashMap<>();

          for (Map.Entry<String, FileIndexEntry> entry : metadataMap.entrySet())
            if (entry.getKey().startsWith(oldPrefix))
              toRename.put(entry.getKey(), entry.getValue());

          for (Map.Entry<String, FileIndexEntry> entry : toRename.entrySet())
          {
            String oldRelPath = entry.getKey(),
                   newRelPath = newPrefix + oldRelPath.substring(oldPrefix.length());

            renameFile(oldRelPath, newRelPath);
          }
        }
        else
        {
          String oldRelPath = relativePath(event.oldPath());

          if (metadataMap.containsKey(oldRelPath))
            renameFile(oldRelPath, relativePath(event.newPath()));
          else if (isIndexable(event.newPath()))
            indexFile(event.newPath());
        }
      }

      case OVERFLOW ->
      {
        if (isInitialBuildComplete())
          consistencyCheck();
      }

      case SHUTDOWN -> { /* handled by stopRequested flag check in backgroundLoop */ }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether {@code filePath}'s current mtime and size match what {@code existing}
   * recorded; i.e. the file has not changed on disk since it was indexed.
   * Only the comparison is shared: callers handle the {@link IOException}
   * from the filesystem probe differently (skip, continue, attempt indexing).
   */
  private static boolean isFileUnchanged(FilePath filePath, FileIndexEntry existing) throws IOException
  {
    return (existing.mtime() == filePath.lastModified().toEpochMilli()) && (existing.size() == filePath.size());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Shared CREATE/MODIFY handling. Caller is responsible for the
   * {@link #inFlightPaths} entry: it's added in {@link #queueEvent} and removed
   * in the caller's finally block. Applies the mtime+size skip, rate-limit,
   * and size-stability mitigations before extracting.
   */
  private void indexWithMitigations(FilePath filePath, String relPath) throws IOException
  {
    if (isIndexable(filePath) == false) return;

    // Skip if the file hasn't actually changed since the last index. Covers
    // the common cloud-sync case where MODIFY fires for an attribute-only
    // touch (xattr update, sync-state bookkeeping), and the Windows
    // DELETE+CREATE save pattern when the resulting file matches what we
    // already indexed. ABANDONED files are skipped on the same unchanged check
    // so a spurious touch doesn't trigger another costly (re-)extraction of a
    // file we've already given up on; a real change resets it to a fresh attempt.

    FileIndexEntry existing = metadataMap.get(relPath);
    if ((existing != null) && (existing.stale() == false) && ((existing.status() == INDEXED) || (existing.status() == ABANDONED)))
    {
      try
      {
        if (isFileUnchanged(filePath, existing)) return;
      }
      catch (IOException e) { /* fall through and attempt indexing */ }
    }

    // Rate-limit re-extraction of the same file. Preserves responsiveness to
    // single-save edits while preventing continuous-save workflows (stress
    // tests, save-on-annotation PDF readers, cloud-sync churn) from
    // saturating the extractor. Index staleness is bounded by
    // MIN_EXTRACTION_INTERVAL_MS.

    Long lastStart = lastExtractionStart.get(relPath);

    if (lastStart != null)
    {
      long sinceLast = System.currentTimeMillis() - lastStart;

      if (sinceLast < MIN_EXTRACTION_INTERVAL_MS)
        if (sleepForMillis(MIN_EXTRACTION_INTERVAL_MS - sinceLast) == false)
          return;
    }

    // Wait for the file to finish being written before we try to extract.
    // A CREATE or MODIFY event that arrives during a cloud-sync download can
    // fire while the file is still partial; extracting then produces garbage
    // text, which gets persisted as FAILED and sticks around until the next
    // startup. If the file never stabilizes, skip and let a later event retry.

    if (waitForSizeStability(filePath) == false) return;

    lastExtractionStart.put(relPath, System.currentTimeMillis());
    extractionFailures.remove(relPath);
    indexFile(filePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void initialBuild()
  {
    Map<String, FilePath> indexableInRegistry = indexableFilesInRegistry();

    // The build visits only the files that are there, so it never reaches the entry of a
    // file that was deleted, moved or renamed while the application was not running. Such
    // entries are dropped first: left in place, the file would stay searchable, and an entry
    // that a configuration change made stale would go on being counted as awaiting
    // re-extraction, until the consistency check.

    try
    {
      removeOrphanedEntries(indexableInRegistry.keySet());
    }
    catch (IOException e)
    {
      logThrowable(e);
    }

    // Sort the indexable files by size ascending

    List<FilePath> indexableFiles = new ArrayList<>(indexableInRegistry.values());

    indexableFiles.sort(Comparator.comparingLong(filePath ->
    {
      try { return filePath.size(); }
      catch (IOException e) { return 0L; }
    }));

    int totalIndexable = indexableFiles.size();
    buildTotalFiles = totalIndexable;
    buildProcessedFiles = 0;

    System.out.println("Full-text indexer: initial build starting (" + totalIndexable + " indexable files, " + metadataMap.size() + " already indexed)");

    fireStatusListener();

    int workerThreads = Math.max(threadCount < 0 ? Runtime.getRuntime().availableProcessors() - 2 : threadCount, 1);

    // Split into small files (parallel) and large files (sequential on dedicated thread)

    List<FilePath> smallFiles = new ArrayList<>(), largeFiles = new ArrayList<>();

    for (FilePath filePath : indexableFiles)
    {
      try
      {
        if (filePath.size() >= LARGE_FILE_THRESHOLD)
          largeFiles.add(filePath);
        else
          smallFiles.add(filePath);
      }
      catch (IOException e) { smallFiles.add(filePath); }
    }

    debugLog("Full-text indexer: " + smallFiles.size() + " small, "
      + largeFiles.size() + " large, " + workerThreads + " worker thread" + (workerThreads == 1 ? "" : "s"));

    AtomicInteger docCount = new AtomicInteger(), skipped = new AtomicInteger(), failed = new AtomicInteger(), noText = new AtomicInteger();
    long startTime = System.currentTimeMillis();

    // Progress reporting thread

    buildProgressReporter = Executors.newSingleThreadScheduledExecutor(runnable -> new HyperThread("FTI-Progress", runnable).asDaemon());

    buildProgressReporter.scheduleAtFixedRate(() ->
    {
      if (stopRequested) return;

      int processed = docCount.get() + skipped.get() + failed.get() + noText.get();
      buildProcessedFiles = processed;

      debugLog("Full-text indexer: " + processed + '/' + totalIndexable
        + " processed (" + docCount.get() + " indexed, " + skipped.get() + " up-to-date, " + noText.get() + " no text, " + failed.get() + " failed)");

      fireStatusListener();

    }, 5, 5, TimeUnit.SECONDS);

    // Shared work queue: workers pull files one at a time instead of receiving
    // thousands of pre-submitted tasks. When stopRequested is set, workers
    // stop polling and exit within one file-processing cycle.

    ConcurrentLinkedQueue<FilePath> workQueue = new ConcurrentLinkedQueue<>(smallFiles);

    // Worker pool for small files

    buildWorkerPool = Executors.newFixedThreadPool(workerThreads, runnable ->
      new HyperThread("FTI-Worker", runnable).asDaemon().atPriority(Thread.MIN_PRIORITY));

    for (int ndx = 0; ndx < workerThreads; ndx++)
      buildWorkerPool.submit(() -> processQueuedFiles(workQueue, docCount, skipped, failed, noText));

    // Dedicated thread for large files

    buildLargeFileExecutor = Executors.newSingleThreadExecutor(runnable ->
      new HyperThread("FTI-LargeFile", runnable).asDaemon().atPriority(Thread.MIN_PRIORITY));

    buildLargeFileExecutor.submit(() -> processQueuedFiles(new ArrayDeque<>(largeFiles), docCount, skipped, failed, noText));

    // All tasks submitted; signal no more will follow

    buildWorkerPool.shutdown();
    buildLargeFileExecutor.shutdown();

    try
    {
      // Wait for workers, processing queued filesystem events during the wait
      // so that file creates, deletes, renames, and modifications are reflected
      // in search without waiting for the entire build to finish.

      waitForExecutorToFinish(buildWorkerPool);

      debugLog("Full-text indexer: worker pool loop exited. stopRequested=" + stopRequested
        + " workQueue.size=" + workQueue.size()
        + " pool.isTerminated=" + (buildWorkerPool == null ? "null" : buildWorkerPool.isTerminated())
        + " processed=" + (docCount.get() + skipped.get() + failed.get() + noText.get()));

      waitForExecutorToFinish(buildLargeFileExecutor);

      debugLog("Full-text indexer: large file loop exited. stopRequested=" + stopRequested
        + " executor.isTerminated=" + (buildLargeFileExecutor == null ? "null" : buildLargeFileExecutor.isTerminated())
        + " processed=" + (docCount.get() + skipped.get() + failed.get() + noText.get())
        + " pdfJS pool=" + (pdfJSExtractorPool == null ? "null" : pdfJSExtractorPool.size() + " available"));
    }
    finally
    {
      workQueue.clear();

      // Wait for in-flight workers to release the IndexWriter before the background thread
      // returns. On a stop/interrupt, waitForExecutorToFinish above bailed immediately, so this
      // is the real drain. Restore the interrupt flag only after both pools are handled, so an
      // interrupt during one pool's wait can't skip the next.

      boolean interrupted = false;

      if (buildWorkerPool != null)
      {
        interrupted = shutdownAndAwait(buildWorkerPool, "worker pool");
        buildWorkerPool = null;
      }

      if (buildLargeFileExecutor != null)
      {
        interrupted |= shutdownAndAwait(buildLargeFileExecutor, "large-file pool");
        buildLargeFileExecutor = null;
      }

      if (interrupted)
        Thread.currentThread().interrupt();

      if (buildProgressReporter != null)
      {
        buildProgressReporter.shutdownNow();
        buildProgressReporter = null;
      }
    }

    int processed = docCount.get() + skipped.get() + failed.get() + noText.get();

    if ((stopRequested == false) && (processed >= totalIndexable))
    {
      System.out.println("Full-text indexer: initial build complete in " + elapsedStr(startTime) + ". "
        + docCount.get() + " indexed, " + skipped.get() + " up-to-date, " + noText.get() + " no text, " + failed.get() + " failed.");

      state = IndexerState.MAINTAINING;

      disposePdfJSExtractorPool();
    }
    else
    {
      debugLog("Full-text indexer: initial build interrupted after " + elapsedStr(startTime) + ". "
        + processed + '/' + totalIndexable + " processed ("
        + docCount.get() + " indexed, " + skipped.get() + " up-to-date, " + noText.get() + " no text, " + failed.get() + " failed).");
    }

    commitAndSave();

    fireStatusListener();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Blocks until {@code executor} terminates, draining and processing queued
   * filesystem events during the wait so that file creates, deletes, renames,
   * and modifications are reflected in search before the whole build finishes,
   * and committing once per {@link #COMMIT_INTERVAL_MS}. When no event is queued
   * it waits on the executor itself, which returns the moment the last worker
   * finishes; the wait is cut into tenth-of-a-second slices so that an arriving
   * event is not held up for long. Returns early if a stop has been requested or
   * the waiting thread is interrupted.
   */
  private void waitForExecutorToFinish(ExecutorService executor)
  {
    while ((stopRequested == false) && (executor.isTerminated() == false))
    {
      try
      {
        if (drainAndProcessEvents(0) == false)
          executor.awaitTermination(100, TimeUnit.MILLISECONDS);
      }
      catch (InterruptedException e) { Thread.currentThread().interrupt(); return; }
      catch (IOException e) { logThrowable(e); }

      if ((System.currentTimeMillis() - lastCommitTime) >= COMMIT_INTERVAL_MS)
        commitAndSave();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Shuts down {@code pool} and waits up to 10s for in-flight workers to release the IndexWriter.
   * Logs a warning if they don't finish in time (the background thread will then proceed while a
   * worker may still hold the writer). Returns {@code true} if the wait was interrupted; the caller
   * restores the interrupt flag once all pools have been drained, so an interrupt during one pool's
   * wait doesn't skip the next.
   */
  private static boolean shutdownAndAwait(ExecutorService pool, String poolName)
  {
    pool.shutdown();

    try
    {
      if (pool.awaitTermination(POOL_DRAIN_TIMEOUT_MS, TimeUnit.MILLISECONDS) == false)
        System.out.println("Full-text indexer: " + poolName + " did not terminate within " + POOL_DRAIN_TIMEOUT_MS + "ms; IndexWriter may still be in use.");

      return false;
    }
    catch (InterruptedException e)
    {
      return true;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The loop that each thread of the initial build runs: takes files from {@code queue} and
   * processes them one at a time until the queue is empty or a stop or rebuild is requested.
   * The worker threads share one queue of the small files; the large-file thread has a queue
   * of its own. An extraction that fails, even by throwing, is an outcome that
   * {@link #processOneFile} counts (see {@link #extractText}); anything else thrown while
   * processing a file ends the loop and is logged here, since the executor would otherwise
   * keep it inside a future that nothing reads.
   */
  private void processQueuedFiles(Queue<FilePath> queue, AtomicInteger docCount, AtomicInteger skipped, AtomicInteger failed, AtomicInteger noText)
  {
    FilePath filePath;
    int fileCount = 0;

    try
    {
      while ((stopRequested == false) && (rebuildRequested == false) && ((filePath = queue.poll()) != null))
      {
        processOneFile(filePath, docCount, skipped, failed, noText);
        fileCount++;
      }
    }
    catch (Throwable t)
    {
      System.out.println("Full-text indexer: " + Thread.currentThread().getName() + " CRASHED after " + fileCount + " files");
      logThrowable(t);
    }

    debugLog("Full-text indexer: " + Thread.currentThread().getName()
      + " exiting after " + fileCount + " files. stopRequested=" + stopRequested + " queueEmpty=" + queue.isEmpty());
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void processOneFile(FilePath filePath, AtomicInteger docCount, AtomicInteger skipped, AtomicInteger failed, AtomicInteger noText)
  {
    if (stopRequested) { skipped.incrementAndGet(); return; }

    String relPath = relativePath(filePath);
    FileIndexEntry existing = metadataMap.get(relPath);

    if (existing != null)
    {
      try
      {
        // A stale entry is due for re-extraction under the current configuration,
        // so it never takes the unchanged-skip regardless of its status; in
        // particular, a stale NO_TEXT file gets a fresh attempt (a newer extractor
        // may succeed where the old one found nothing).

        if (isFileUnchanged(filePath, existing) && (existing.stale() == false))
        {
          if (existing.status() == NO_TEXT)
          {
            noText.incrementAndGet();
            return;
          }

          if (existing.status() != FAILED)
          {
            skipped.incrementAndGet();
            return;
          }

          // FAILED with unchanged mtime/size: retry in case the failure was
          // transient (virus scanner lock, Dropbox sync, etc.)
        }
      }
      catch (IOException e) { skipped.incrementAndGet(); return; }

      // File changed on disk, is stale after a config change, or is retrying a
      // prior failure; clear any prior failure so it gets a fresh attempt

      extractionFailures.remove(relPath);
    }

    try
    {
      indexFile(filePath);

      if (extractionFailures.contains(relPath))
      {
        FileIndexEntry entry = metadataMap.get(relPath);

        if ((entry != null) && (entry.status() == NO_TEXT))
          noText.incrementAndGet();
        else
          failed.incrementAndGet();
      }
      else
        docCount.incrementAndGet();
    }
    catch (IOException e)
    {
      System.out.println("Full-text indexer: error indexing " + filePath + ": " + getThrowableMessage(e));
      failed.incrementAndGet();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The files the index should hold: every file in the registry that is indexable, by its
   * path relative to the database root.
   */
  private Map<String, FilePath> indexableFilesInRegistry()
  {
    Map<String, FilePath> indexableInRegistry = new HashMap<>();

    for (FilePath filePath : registry.allPaths())
      if ((filePath.isDirectory() == false) && isIndexable(filePath))
        indexableInRegistry.put(relativePath(filePath), filePath);

    return indexableInRegistry;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Drops the entries of files the index should not hold: files gone from the registry
   * (deleted, moved or renamed without the indexer being told), files covered by an
   * exclusion added since they were indexed, and files otherwise not indexable.
   * Called from the background thread only.
   *
   * @param indexableRelPaths the paths of the files the index should hold; see {@link #indexableFilesInRegistry}
   * @return whether any entry was dropped
   */
  private boolean removeOrphanedEntries(Set<String> indexableRelPaths) throws IOException
  {
    List<String> orphans = metadataMap.keySet().stream().filter(relPath -> indexableRelPaths.contains(relPath) == false).toList();

    if (orphans.isEmpty()) return false;

    for (String relPath : orphans)
      removeFile(relPath);

    System.out.println("Full-text indexer: dropped " + orphans.size() + " entry/entries whose file is gone or is not indexable");

    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void consistencyCheck() throws IOException
  {
    Map<String, FilePath> indexableInRegistry = indexableFilesInRegistry();

    boolean changed = removeOrphanedEntries(indexableInRegistry.keySet());

    // Add missing entries and reindex changed or stale entries

    for (Map.Entry<String, FilePath> entry : indexableInRegistry.entrySet())
    {
      if (stopRequested) return;

      String relPath = entry.getKey();
      FileIndexEntry existing = metadataMap.get(relPath);

      if (existing != null)
      {
        try
        {
          // The stale check is a backstop: a stale entry that slipped through the
          // build (e.g. its attribute probe failed transiently) gets re-extracted here

          if (isFileUnchanged(entry.getValue(), existing) && (existing.stale() == false))
            continue;
        }
        catch (IOException e) { continue; }

        // File changed on disk or is stale; clear any prior failure so it gets a fresh attempt

        extractionFailures.remove(relPath);
      }

      indexFile(entry.getValue());
      changed = true;
    }

    if (changed)
      commitAndSave();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Polls the file's size a few times with {@link #SIZE_STABILITY_DELAY_MS}
   * between probes to determine whether the file is mid-write. Returns
   * {@code true} when two consecutive probes agree, {@code false} if the size
   * keeps changing past {@link #SIZE_STABILITY_RETRIES} attempts (or if size
   * cannot be read, implying the file was deleted or is locked). Also returns
   * {@code false} if the wait is interrupted, so that the caller does not go
   * on to extract the file on an interrupted thread.
   */
  private static boolean waitForSizeStability(FilePath filePath)
  {
    try
    {
      long lastSize = filePath.size();

      for (int attempt = 0; attempt < SIZE_STABILITY_RETRIES; attempt++)
      {
        if (sleepForMillis(SIZE_STABILITY_DELAY_MS) == false) return false;

        long size = filePath.size();

        if (size == lastSize) return true;
        lastSize = size;
      }

      return false;
    }
    catch (IOException e) { return false; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds a Lucene {@link Document} with the index's field schema. The single
   * place that encodes the document structure (field names, field types,
   * pageOffsets encoding), so a schema change is one edit rather than three.
   *
   * @param path        the document path (stored, indexed as a single term)
   * @param content     the extracted text (tokenized, stored)
   * @param pageOffsets page boundary offsets, or null for non-paginated content
   * @param pageCount   the page count, or null to omit the pageCount field even
   *                    when pageOffsets is present (temporary converted-PDF index)
   */
  private static Document buildLuceneDocument(String path, String content, int[] pageOffsets, Integer pageCount)
  {
    Document doc = new Document();
    doc.add(new StringField("path", path, Field.Store.YES));
    doc.add(new Field("content", content, CONTENT_FIELD_TYPE));

    if (pageOffsets != null)
    {
      doc.add(new StoredField("pageOffsets", encodePageOffsets(pageOffsets)));

      if (pageCount != null)
        doc.add(new StoredField("pageCount", pageCount));
    }

    return doc;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void indexFile(FilePath filePath) throws IOException
  {
    String relPath = relativePath(filePath);

    // Capture mtime and size before extraction so the metadata records the
    // filesystem state that corresponds to the extracted content. If the file
    // changes during extraction, the recorded mtime will be stale, and the
    // next consistency check will correctly flag it for re-indexing.

    long mtime, size;

    try
    {
      mtime = filePath.lastModified().toEpochMilli();
      size = filePath.size();
    }
    catch (IOException e)
    {
      // Couldn't stat the file: it likely vanished or was locked between enumeration and now
      // (common with cloud sync). Log and flag it as a failure for this pass so processOneFile
      // counts it as failed rather than silently indexed. No metadata entry is written, so a
      // later consistency check or rebuild reindexes it if it reappears.

      System.out.println("Full-text indexer: could not read attributes of " + filePath + ": " + getThrowableMessage(e));
      extractionFailures.add(relPath);
      return;
    }

    if (size == 0)
    {
      markAsNoText(relPath, mtime, size, null);  // No extractor runs on an empty file
      extractionFailures.add(relPath);
      return;
    }

    ExtractorKind extractorKind = extractorKindFor(filePath);
    ExtractionResult result = extractText(filePath, extractorKind);

    if (stopRequested) return;

    if (result == null)
    {
      markAsFailed(relPath, mtime, size, extractorKind);
      extractionFailures.add(relPath);
      return;
    }

    if (result.text().isBlank())
    {
      debugLog("Full-text indexer: no text extracted from " + filePath);

      markAsNoText(relPath, mtime, size, extractorKind);
      extractionFailures.add(relPath);
      return;
    }

    Document doc = buildLuceneDocument(relPath, result.text(), result.pageOffsets(), result.pageCount());

    writer.updateDocument(new Term("path", relPath), doc);

    putMetadataEntry(relPath, mtime, size, INDEXED, extractorKind);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Records the result of a fresh extraction attempt, which by definition ran
   *  under the current configuration, so the entry is never stale. */
  private void putMetadataEntry(String relPath, long mtime, long size, FileIndexEntry.IndexStatus status, ExtractorKind extractorKind)
  {
    metadataMap.put(relPath, new FileIndexEntry(mtime, size, status, extractorKind, false));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Marks a file as having no extractable text: removes any prior Lucene
   * document and records a NO_TEXT metadata entry. The two operations are a
   * consistency contract; the Lucene index and the metadata map must not
   * disagree about a file, so they are paired in one helper.
   */
  private void markAsNoText(String relPath, long mtime, long size, ExtractorKind extractorKind) throws IOException
  {
    writer.deleteDocuments(new Term("path", relPath));
    putMetadataEntry(relPath, mtime, size, NO_TEXT, extractorKind);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Marks a file as having failed extraction: removes any prior Lucene
   * document and records a FAILED metadata entry, escalated to ABANDONED on a
   * second consecutive unchanged failure. See {@link #markAsNoText}
   * for the delete/metadata consistency contract.
   */
  private void markAsFailed(String relPath, long mtime, long size, ExtractorKind extractorKind) throws IOException
  {
    writer.deleteDocuments(new Term("path", relPath));

    // Retry cap: if this file already failed on its previous attempt and has not
    // changed since (same mtime and size), give up on it (ABANDONED) so it stops
    // being retried on every startup. A transient failure clears on the first
    // retry; a file that fails twice unchanged is treated as permanently
    // unindexable until it changes (which resets it to a fresh FAILED) or the
    // index is rebuilt. A prior ABANDONED counts as the failed strike too, so a
    // re-attempt of an unchanged abandoned file stays ABANDONED. A stale prior
    // failure does not count as a strike: it happened under an older configuration,
    // so this failure is the first attempt under the current one.

    FileIndexEntry prior = metadataMap.get(relPath);

    boolean priorFailedUnchanged = (prior != null)
        && prior.status().isFailedOrAbandoned()
        && (prior.stale() == false)
        && (prior.mtime() == mtime)
        && (prior.size() == size);

    putMetadataEntry(relPath, mtime, size, priorFailedUnchanged ? ABANDONED : FAILED, extractorKind);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void removeFile(String relativePath) throws IOException
  {
    writer.deleteDocuments(new Term("path", relativePath));
    metadataMap.remove(relativePath);
    extractionFailures.remove(relativePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Handle a file rename. When both the old and new extensions are indexable, this
   * attempts to reuse the stored content from the existing Lucene document rather
   * than re-extracting via pdf.js/Tika, since {@link #extractText} dispatches on the
   * detected media type (content magic, with the filename only as a hint), so the
   * extracted text does not normally depend on the file extension.
   * <p>
   * Falls back to full re-extraction if the old document is not yet visible in the
   * searcher (e.g., CREATE followed by RENAME in the same event batch before a
   * searcher refresh).
   */
  private void renameFile(String oldRelPath, String newRelPath) throws IOException
  {
    FileIndexEntry oldEntry = metadataMap.remove(oldRelPath);
    extractionFailures.remove(oldRelPath);

    FilePath newFile = dbRoot.resolve(newRelPath);
    boolean newIsIndexable = newFile.exists() && isIndexable(newFile);

    // Try to reuse stored content when both old and new are indexable

    if (newIsIndexable && (searcherMgr != null))
    {
      boolean reused = withSearcher(searcher ->
      {
        int docID = findDocIDByPath(searcher, oldRelPath);

        if (docID < 0) return false;

        Document oldDoc = searcher.storedFields().document(docID);
        String content = oldDoc.get("content");

        if (content == null) return false;

        writer.deleteDocuments(new Term("path", oldRelPath));

        String pageOffsetsStr = oldDoc.get("pageOffsets");

        Document newDoc = buildLuceneDocument
        (
          newRelPath, content, decodePageOffsets(pageOffsetsStr),
          (pageOffsetsStr != null) ? oldDoc.getField("pageCount").numericValue().intValue() : null
        );

        writer.addDocument(newDoc);

        FileIndexEntry.IndexStatus status;
        ExtractorKind extractorKind;
        long mtime, size;

        if (oldEntry != null)
        {
          status = oldEntry.status();
          extractorKind = oldEntry.extractorKind();
          mtime = oldEntry.mtime();
          size = oldEntry.size();
        }
        else
        {
          status = INDEXED;
          extractorKind = extractorKindFor(newFile);
          mtime = newFile.lastModified().toEpochMilli();
          size = newFile.size();
        }

        // Not putMetadataEntry: the reused content came from the old extraction, so the
        // old entry's extractor and staleness carry over rather than being reset

        metadataMap.put(newRelPath, new FileIndexEntry(mtime, size, status, extractorKind, (oldEntry != null) && oldEntry.stale()));
        return true;
      });

      if (reused) return;
    }

    // Fall back: stored content not available (CREATE+RENAME before searcher refresh)
    // or new extension is not indexable

    writer.deleteDocuments(new Term("path", oldRelPath));

    if (newIsIndexable)
      indexFile(newFile);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Picks the extractor from the detected media type (content magic, with the filename only as a hint). */
  private static ExtractorKind extractorKindFor(FilePath filePath)
  {
    return getMediaType(filePath).toString().contains("pdf") ? ExtractorKind.PDFJS : ExtractorKind.TIKA;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Extracts a file's text with the given extractor, or returns null if the extraction failed.
   * An extractor that throws fails the extraction too: a parser can throw an Error, such as
   * StackOverflowError or OutOfMemoryError, on some files. The file is then recorded as failed
   * like any other, and abandoned if it fails again unchanged, instead of the throwable ending
   * the thread that is indexing it.
   */
  private ExtractionResult extractText(FilePath filePath, ExtractorKind extractorKind)
  {
    if (stopRequested || (tika == null)) return null;

    Function<FilePath, ExtractionResult> tikaStandIn = tikaStandInForTesting;

    try
    {
      return switch (extractorKind)
      {
        case PDFJS -> extractViaPdfJS(filePath);
        case TIKA  -> (tikaStandIn == null) ? extractViaTika(filePath) : tikaStandIn.apply(filePath);
      };
    }
    catch (Throwable t)
    {
      System.out.println("Full-text indexer: failed to extract " + filePath + ": " + getThrowableMessage(t));
      logThrowable(t);
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void disposePdfJSExtractorPool()
  {
    if ((pdfJSExtractorPool == null) && liveExtractors.isEmpty()) return;

    // Null the field first so any in-flight worker's finally block sees a disposed pool and releases
    // its own held extractor. Then dispose every extractor we created, both the idle ones still in
    // the queue and any currently checked out by a worker. abort() unblocks a worker parked in
    // future.get; disposeExtractor() is idempotent, so a concurrent dispose from that worker is safe.

    pdfJSExtractorPool = null;

    for (PDFJSTextExtractor extractor : liveExtractors)
    {
      extractor.abort();
      disposeExtractor(extractor);
    }

    debugLog("Full-text indexer: pdf.js extractor pool disposed");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Creates and initializes the pool of pdf.js extractor instances. Each instance
   * is a separate off-screen Chromium process. For the initial build the pool is
   * sized to roughly the worker/core count (plus one for the dedicated large-file
   * thread) and then clamped to a ceiling based on physical RAM; for incremental
   * indexing a pool of 1 is created on demand. If any instance fails to initialize,
   * the pool is populated with however many succeeded.
   */
  private synchronized void initPdfJSExtractorPool(boolean forBuild)
  {
    if (pdfJSExtractorPool != null) return;

    int poolSize;

    if (forBuild)
    {
      // pdf.js instances are heavyweight: each is a Chromium process that, while extracting a large PDF, can
      // hold 1GB+ resident. Scale with available cores, then clamp to a hard ceiling based on physical RAM so
      // the Chromium processes plus the JVM heap and the OS cannot exhaust memory.

      int workerThreads = Math.max(threadCount < 0 ? Runtime.getRuntime().availableProcessors() - 2 : threadCount, 1);
      long totalMemoryMB = ((OperatingSystemMXBean) ManagementFactory.getOperatingSystemMXBean()).getTotalMemorySize() / (1024 * 1024);
      int coreBasedInstances = Math.max((Runtime.getRuntime().availableProcessors() + 2) / 4, 1);

      // One instance per worker, plus one for the dedicated large-file thread, so the small-file workers and
      // the large-file executor don't contend for a single extractor.

      int desiredInstances = Math.min(workerThreads, coreBasedInstances) + 1;  // +1 for large-file executor

      // Hard ceiling on the TOTAL number of Chromium processes, by physical RAM.

      int memoryCap = totalMemoryMB <= 4096 ? 1 : totalMemoryMB <= 16384 ? 2 : totalMemoryMB <= 32768 ? 3 : 5;

      poolSize = Math.clamp(desiredInstances, 1, memoryCap);
    }
    else
    {
      poolSize = 1;  // Single instance for incremental indexing
    }

    LinkedBlockingQueue<PDFJSTextExtractor> pool = new LinkedBlockingQueue<>(poolSize);

    debugLog("Full-text indexer: initializing " + poolSize + " pdf.js extractor instance(s)...");

    for (int ndx = 0; ndx < poolSize; ndx++)
    {
      PDFJSTextExtractor extractor = createExtractor();

      if (extractor == null) break;  // stop on first failure (e.g. out of memory); use however many succeeded

      pool.offer(extractor);
    }

    if (pool.isEmpty())
    {
      System.out.println("Full-text indexer: no pdf.js extractors available; PDFs cannot be extracted and will be marked failed");
    }
    else
    {
      debugLog("Full-text indexer: " + pool.size() + " pdf.js extractor(s) ready");

      pdfJSExtractorPool = pool;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Creates and initializes a single pdf.js extractor instance (one Chromium process), or returns null if
   *  initialization fails (e.g. out of memory). Synchronized so concurrent pool replacements don't spawn
   *  Chromium instances in parallel, matching the sequential creation in {@link #initPdfJSExtractorPool}. */
  private synchronized PDFJSTextExtractor createExtractor()
  {
    try
    {
      PDFJSTextExtractor extractor = new PDFJSTextExtractor();
      extractor.initialize();
      liveExtractors.add(extractor);
      return extractor;
    }
    catch (Exception e)
    {
      System.out.println("Full-text indexer: pdf.js extractor failed to initialize: " + getThrowableMessage(e));
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Dispose a pdf.js extractor and drop it from {@link #liveExtractors}. Idempotent and thread-safe:
   *  {@code dispose()} is synchronized and a no-op once already disposed, so a concurrent call from a
   *  worker's finally block and from {@link #disposePdfJSExtractorPool} is harmless.
   *  <p>
   *  Dispose the Browser BEFORE removing from {@link #liveExtractors}: a concurrent
   *  {@link #disposePdfJSExtractorPool} (e.g. from {@link #close}) must still find this
   *  extractor and block on dispose()'s synchronized lock until disposal actually completes. Removing
   *  first would let that pool-dispose report "disposed" while a Browser is still being torn down on
   *  another thread, so the engine teardown that follows would race it. */
  private void disposeExtractor(PDFJSTextExtractor extractor)
  {
    extractor.dispose();
    liveExtractors.remove(extractor);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private ExtractionResult extractViaPdfJS(FilePath filePath)
  {
    if (pdfJSExtractorPool == null)
      initPdfJSExtractorPool(isInitialBuildComplete() == false);

    // Snapshot the pool reference so subsequent poll/offer operate on the same
    // queue even if dispose nulls the field mid-extraction.

    LinkedBlockingQueue<PDFJSTextExtractor> pool = pdfJSExtractorPool;
    if (pool == null) return null;  // Initialization failed

    PDFJSTextExtractor extractor = null;

    try
    {
      // Poll in one-second slices instead of a single long timed poll. Workers parked here
      // waiting for a free extractor are never interrupted, and nothing returns an extractor
      // to the pool during shutdown, so a single poll would wait out the full extraction
      // timeout. Slicing lets a parked worker notice a stop or rebuild request within a second.

      long timeoutSeconds = PDFJSTextExtractor.extractionTimeoutSeconds();

      for (long secondsWaited = 0; (extractor == null) && (secondsWaited < timeoutSeconds); secondsWaited++)
      {
        if (stopRequested || rebuildRequested) return null;

        extractor = pool.poll(1, TimeUnit.SECONDS);
      }
    }
    catch (InterruptedException e)
    {
      Thread.currentThread().interrupt();
      System.out.println("Full-text indexer: pdf.js pool poll interrupted for " + filePath);
      return null;
    }

    if (extractor == null)
    {
      System.out.println("Full-text indexer: pdf.js pool exhausted for " + filePath);
      return null;
    }

    try
    {
      PDFJSTextExtractor.ExtractionResult jsResult = extractor.extractText(filePath);

      if (jsResult == null)
      {
        // Stay quiet when a stop or rebuild request aborted the extraction: the null result
        // is the abort taking effect, not a per-file failure worth logging.

        if ((stopRequested == false) && (rebuildRequested == false))
          System.out.println("Full-text indexer: pdf.js returned null for " + filePath);

        return null;
      }

      // Text density check: if nearly empty, likely image-only or encrypted.
      // Return empty text (not null) so the caller marks it NO_TEXT, not FAILED.

      int pageCount = jsResult.pageCount();

      if ((jsResult.text().length() / Math.max(pageCount, 1)) < 10)
        return new ExtractionResult("", null, pageCount);

      return new ExtractionResult(jsResult.text(), jsResult.pageOffsets(), pageCount);
    }
    finally
    {
      // During shutdown (stopRequested) do nothing here: leave the held extractor in liveExtractors for
      // close()'s disposePdfJSExtractorPool() to dispose after the background-thread join, so a worker's
      // disposal cannot race the join or the engine teardown that follows.

      if (stopRequested == false)
      {
        // dispose ran while we were extracting (pdfJSExtractorPool nulled and the queue already drained):
        // dispose the held extractor rather than returning it to an orphaned queue, which would leak the
        // underlying Chromium process.

        if (pdfJSExtractorPool == null)
          disposeExtractor(extractor);
        else if (extractor.isReady() && (extractor.extractionCount() < EXTRACTOR_RECYCLE_INTERVAL))
          pool.offer(extractor);
        else
        {
          // Replace this extractor with a fresh Chromium process, for one of two reasons:
          //   - It is poisoned: a timeout left it un-ready (see PDFJSTextExtractor's timeout handling), so it
          //     would now return null for every remaining file.
          //   - It has handled EXTRACTOR_RECYCLE_INTERVAL files: its Chromium RSS has likely crept up (native /
          //     V8 retention that pdf.destroy() does not return to the OS).
          // Either way, dispose the process and put a fresh instance back so the pool does not degrade.

          debugLog("Full-text indexer: " + (extractor.isReady()
            ? "recycling pdf.js extractor after " + extractor.extractionCount() + " extractions"
            : "replacing unresponsive pdf.js extractor"));

          disposeExtractor(extractor);

          PDFJSTextExtractor replacement = createExtractor();
          if (replacement != null)
          {
            // disposePdfJSExtractorPool may have run while the replacement was being created;
            // its liveExtractors sweep (weakly consistent iteration) can miss an extractor added
            // mid-iteration, so don't return the replacement to the orphaned queue; dispose it.

            if (pdfJSExtractorPool == null)
              disposeExtractor(replacement);
            else
              pool.offer(replacement);
          }
        }
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private ExtractionResult extractViaTika(FilePath filePath)
  {
    // The same parse as Tika.parseToString(Path), with a Metadata object of our own so that
    // the warnings the parser records can be read afterward

    Metadata metadata = new Metadata();
    String text;

    try (TikaInputStream stream = TikaInputStream.get(filePath.toPath(), metadata))
    {
      text = tika.parseToString(stream, metadata);
    }
    catch (Exception e)
    {
      if (getMediaType(filePath).toString().contains("onenote"))
        return scrapeOneNoteSection(filePath, "OneNote parser rejected " + filePath + " (" + getThrowableMessage(e) + ")");

      System.out.println("Full-text indexer: failed to extract " + filePath + ": " + getThrowableMessage(e));
      return null;
    }

    if (tikasOneNoteTextIsIncomplete(metadata))
      return scrapeOneNoteSection(filePath, "OneNote parser could not read the whole structure of " + filePath);

    return new ExtractionResult(text, null, 0);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether Tika's OneNote parser left text of a section out. It does so in two ways, and
   * the warning it records is the only sign of either: it gives up on the section's structure
   * and falls back to a string dump of its own, which keeps a run only when the run holds at
   * least two words, so one-word entries are lost; or its walk of the structure stops partway
   * and it keeps only the text read until then.
   */
  static boolean tikasOneNoteTextIsIncomplete(Metadata metadata)
  {
    return Arrays.stream(metadata.getValues(TikaCoreProperties.TIKA_META_EXCEPTION_WARNING))
                 .anyMatch(warning -> warning.endsWith(ONENOTE_STRING_DUMP_WARNING_ENDING) ||
                                      warning.endsWith(ONENOTE_PARTIAL_OUTPUT_WARNING_ENDING));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Indexes a OneNote section from the readable runs of its file, in place of the text
   * Tika's parser could not give in full. The runs give the words of the notes, though not
   * their order; see {@link OneNoteStringScrape}.
   *
   * @param whyScraped begins the log line saying that the section was indexed from its
   *                   strings, and names the file
   */
  private static ExtractionResult scrapeOneNoteSection(FilePath filePath, String whyScraped)
  {
    try
    {
      String text = OneNoteStringScrape.scrape(filePath);

      System.out.println("Full-text indexer: " + whyScraped + "; indexed the strings found in the file instead");
      return new ExtractionResult(text, null, 0);
    }
    catch (Exception e)
    {
      System.out.println("Full-text indexer: failed to extract " + filePath + ": " + getThrowableMessage(e));
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean isLucenePopulated(FilePath lucenePath)
  {
    try (var stream = Files.list(lucenePath.toPath()))
    {
      // A lone write.lock is not index content: a hard-killed process leaves one behind
      // in an otherwise empty directory, and counting it would make the metadata/Lucene
      // mismatch check in bringOnline wipe and rebuild over nothing.

      return stream.anyMatch(path -> IndexWriter.WRITE_LOCK_NAME.equals(path.getFileName().toString()) == false);
    }
    catch (IOException e) { return false; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static class PageAwareFormatter extends PassageFormatter
  {
    private int[] pageOffsets;
    private List<SearchResult.PageMatch> lastResult = List.of();

    private void setPageOffsets(int[] offsets)           { this.pageOffsets = offsets; }
    private List<SearchResult.PageMatch> getLastResult() { return lastResult; }

  //---------------------------------------------------------------------------

    @Override public Object format(Passage[] passages, String content)
    {
      List<SearchResult.PageMatch> matches = new ArrayList<>();

      for (Passage passage : passages)
      {
        String snippet = content.substring(passage.getStartOffset(), passage.getEndOffset());

        int pageNum = 0;

        if ((pageOffsets != null) && (passage.getNumMatches() > 0))
          pageNum = findPage(pageOffsets, passage.getMatchStarts()[0]);

        List<SearchResult.HitRange> hitRanges = new ArrayList<>();
        int passageStart = passage.getStartOffset(),
            passageEnd   = passage.getEndOffset();

        for (int ndx = 0; ndx < passage.getNumMatches(); ndx++)
        {
          // Clamp to the passage; a wide-slop phrase match can extend past the passage
          // boundary, which would put the hit range out of the snippet's bounds.

          int hitStart = Math.max(passage.getMatchStarts()[ndx], passageStart) - passageStart,
              hitEnd   = Math.min(passage.getMatchEnds  ()[ndx], passageEnd  ) - passageStart;

          if (hitEnd > hitStart)
            hitRanges.add(new SearchResult.HitRange(hitStart, hitEnd));
        }

        // Hits that overlap become one, since a query's clauses can match the same word (as in
        // "egalitarian OR egalitarian*"), or a word within a phrase; each match is then
        // highlighted once and counted once, as countMatchesPerFile counts it

        matches.add(new SearchResult.PageMatch
        (
          pageNum, passage.getStartOffset(), passage.getEndOffset(),
          snippet, passage.getScore(), FTSUtil.mergeOverlapping(hitRanges)
        ));
      }

      lastResult = matches;

      return matches;
    }

  //---------------------------------------------------------------------------

    /**
     * Binary search for the largest ndx where {@code offsets[ndx] <= charOffset}.
     * Returns a 1-based page number for PDFs.
     */
    private static int findPage(int[] offsets, int charOffset)
    {
      int lo = 0, hi = offsets.length - 2;  // -2 because last element is sentinel

      while (lo <= hi)
      {
        int mid = (lo + hi) >>> 1;

        if (offsets[mid] <= charOffset)
          lo = mid + 1;
        else
          hi = mid - 1;
      }

      return lo;  // 1-based: page 1 if charOffset is in [offsets[0], offsets[1])
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static String encodePageOffsets(int[] offsets)
  {
    return Arrays.stream(offsets).mapToObj(String::valueOf).collect(Collectors.joining(","));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static int[] decodePageOffsets(String encoded)
  {
    return strNullOrEmpty(encoded) ? null : Arrays.stream(encoded.split(",")).mapToInt(Integer::parseInt).toArray();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Whether the file is in the database's XML folder, whose files are reserved for the database
   *  and never indexed. */
  private boolean isInXmlFolder(FilePath filePath) { return xmlFolder.contains(filePath); }

  /** Whether {@code relPath} is in one of the folders the in-app test runners create their files in
   *  ({@link org.hypernomicon.util.TestContext#IN_APP_TEST_FOLDER_NAMES TestContext.IN_APP_TEST_FOLDER_NAMES}),
   *  which a debugging session, the only kind in which the Test Console can start the runners,
   *  reserves for the tests and never indexes. Unlike an excluded folder, this is not the user's
   *  setting: it is neither saved nor shown in Settings. */
  private boolean isInTestRunnerFolder(String relPath)
  {
    return (debugging() || testRunnerFoldersReservedForTesting) && IN_APP_TEST_FOLDER_NAMES.stream().anyMatch(folder -> relPath.startsWith(folder + '/'));
  }

  /** Whether a listing reports the file as reserved: anything in the database's XML folder, any
   *  other file the database protects, such as its .hdb file and its lock and message files, and in
   *  a debugging session anything in the in-app test runners' folders. Indexing does not check the
   *  other protected files, since they are of types it never reads. */
  private boolean isReservedFile(FilePath filePath)
  {
    return isInXmlFolder(filePath) || protectedFiles.test(filePath) || isInTestRunnerFolder(relativePath(filePath));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private boolean isIndexable(FilePath filePath)
  {
    if (FilePath.isEmpty(filePath) || isInXmlFolder(filePath) || isInTestRunnerFolder(relativePath(filePath)) || isExcluded(filePath))
      return false;

    String fileNameStr = filePath.getNameOnly().toString();

    if (FilePath.isTemporaryFile(fileNameStr) || matchesAnyPattern(fileNameStr, excludedFileMasks))
      return false;

    // Skip paths that don't resolve to a real file on disk. On case-sensitive
    // filesystems, a record whose stored file_name differs in case from the actual
    // file yields a registry FilePath pointing at a non-existent path (a phantom);
    // the real file is still indexed via its own filesystem-walk entry, so skipping
    // the phantom loses no content and stops it being re-indexed on every startup.

    if (filePath.isFile() == false)
      return false;

    return hasIndexableExtension(fileNameStr);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static boolean matchesAnyPattern(String filenameStr, List<PathMatcher> matchers)
  {
    if (matchers.isEmpty()) return false;

    // See parseFileMask: the patterns are lowercased, so lowercase the filename too for
    // case-insensitive matching that behaves the same on every platform.

    Path filenamePath = Path.of(filenameStr.toLowerCase(Locale.ROOT));

    return matchers.stream().anyMatch(matcher -> matcher.matches(filenamePath));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String relativePath(FilePath filePath)
  {
    FilePath relative = dbRoot.relativize(filePath);
    return (relative != null) ? relative.toString().replace('\\', '/') : filePath.toString().replace('\\', '/');
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Commits the Lucene index, refreshes the searcher, and saves the metadata map.
   *  Called from the background thread, plus once from bringOnline()'s purge of
   *  entries no longer indexable before that thread exists; never concurrently, so
   *  commits cannot race.
   *  <p>
   *  The metadata is snapshotted <em>before</em> the Lucene commit because worker
   *  threads may call {@code writer.updateDocument()} then
   *  {@code putMetadataEntry()} between a commit and the subsequent metadata
   *  write, which would save metadata for documents not yet in the committed
   *  index. Snapshotting first guarantees that every entry in the saved metadata
   *  has a corresponding Lucene buffer entry (because {@link #indexFile} writes
   *  the buffer before the map), and the commit flushes all buffered entries.
   *  So committed Lucene >= saved metadata.
   *  <p>
   *  On crash between the commit and the metadata write, metadata may lag behind
   *  Lucene; the next build's mtime/size check in {@link #processOneFile}
   *  re-indexes any files whose metadata was lost. */
  private void commitAndSave()
  {
    // Never commit once shutdown has begun: close() performs the authoritative final commit
    // (non-fast path) or rollback (fast path) after joining this thread, and a commit here
    // would race that writer teardown. stopRequested is set as close()'s first action, before
    // it waits to join the background thread, so this guard reliably sees the shutdown.

    if ((writer == null) || stopRequested) return;

    try
    {
      String metadataSnapshot = buildMetadataJson();

      writer.commit();
      searcherMgr.maybeRefresh();

      writeMetadataSnapshot(metadataSnapshot);
      lastCommitTime = System.currentTimeMillis();
    }
    catch (Exception e)
    {
      System.out.println("Full-text indexer: commitAndSave failed");
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private boolean isExcluded(FilePath filePath)
  {
    return (excludedPaths.size() > 0) && isRelPathExcluded(relativePath(filePath));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether {@code relPath} falls under an excluded folder: it either equals an
   * excluded path or sits beneath one. The {@code '/'} boundary check prevents
   * a folder named "foobar" from being excluded by an exclusion of "foo".
   */
  private boolean isRelPathExcluded(String relPath)
  {
    return excludedPaths.stream().anyMatch(excluded -> relPath.startsWith(excluded + '/') || relPath.equals(excluded));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @FunctionalInterface
  private interface SearcherTask<T>
  {
    T execute(IndexSearcher searcher) throws IOException;
  }

//---------------------------------------------------------------------------

  /**
   * Acquires an {@link IndexSearcher} from {@link #searcherMgr}, runs {@code task}
   * against it, and guarantees the searcher is released. Centralizes the
   * acquire/finally-release pair so individual search methods cannot leak a
   * searcher by forgetting the {@code finally}.
   * <p>
   * {@link IOException} from the task (or from acquire/release) propagates to the
   * caller. Error handling genuinely differs per call site (log-and-return-default
   * for queries, propagate for the rename event handler), so it is left to each
   * caller rather than fixed here.
   */
  private <T> T withSearcher(SearcherTask<T> task) throws IOException
  {
    IndexSearcher searcher = searcherMgr.acquire();

    try
    {
      return task.execute(searcher);
    }
    finally
    {
      searcherMgr.release(searcher);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Finds the Lucene internal doc ID of the single document whose "path" field
   * equals {@code relPath}. Centralizes the path-term single-document lookup
   * (the "path" field name and the {@code search(query, 1)} idiom); callers
   * fetch whichever stored fields they need from the returned ID, since the
   * field set genuinely differs per call site.
   *
   * @return the Lucene doc ID, or -1 if no document has that path
   */
  private static int findDocIDByPath(IndexSearcher searcher, String relPath) throws IOException
  {
    TopDocs topDocs = searcher.search(new TermQuery(new Term("path", relPath)), 1);

    return (topDocs.scoreDocs.length == 0) ? -1 : topDocs.scoreDocs[0].doc;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Reads a document's "path" field and stops. Asking for the field by name instead would
   * still be slow for PDFs: Lucene skips past each unrequested field unless it is the
   * document's last, and a PDF's path is followed by its whole text and then its page
   * offsets, so reading just the path would decompress the whole text. The path is stored
   * first (see {@link #buildLuceneDocument}), so stopping after it reads almost nothing else.
   *
   * @return the path, or {@code null} if the document has none
   */
  private static String readPath(StoredFields storedFields, int docID) throws IOException
  {
    PathFieldVisitor visitor = new PathFieldVisitor();
    storedFields.document(docID, visitor);
    return visitor.path;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final class PathFieldVisitor extends StoredFieldVisitor
  {
    private String path;

    @Override public Status needsField(FieldInfo fieldInfo)
    {
      if (path != null) return Status.STOP;

      return "path".equals(fieldInfo.name) ? Status.YES : Status.NO;
    }

    @Override public void stringField(FieldInfo fieldInfo, String value) { path = value; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Retrieves the page offset array for a document from the Lucene index.
   * Used by FTS hit highlighting to convert absolute text offsets to page-relative offsets.
   *
   * @param relativePath the document path relative to the database root
   * @return the page offsets array (pageCount + 1 elements with trailing sentinel), or null
   */
  public int[] getPageOffsets(String relativePath)
  {
    if ((searcherMgr == null) || (relativePath == null)) return null;

    try
    {
      return withSearcher(searcher ->
      {
        int docID = findDocIDByPath(searcher, relativePath);

        if (docID < 0) return null;

        String encoded = searcher.storedFields().document(docID).get("pageOffsets");
        return decodePageOffsets(encoded);
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Counts the files that a Lucene query string matches within a search scope; see
   * {@link #countMatches(Query, String, Set, String)}.
   */
  public int countMatches(String queryStr, String fileMask, Set<String> pathScope, String folderPrefix) throws ParseException
  {
    return (searcherMgr == null) || (analyzer == null)
      ? 0
      : countMatches(parseQuery(analyzer, queryStr), fileMask, pathScope, folderPrefix);
  }

//---------------------------------------------------------------------------

  /**
   * Counts the files that a pre-built query matches anywhere in the index.
   *
   * @return the number of matching files, or 0 on error
   */
  public int countMatches(Query query)
  {
    return countMatches(query, null, null, null);
  }

//---------------------------------------------------------------------------

  /**
   * Counts the files that a search with this scope finds, applying the same path-scope,
   * folder and file-mask filters as {@link #searchLight(Query, int, String, Set, String)}.
   * Without a file mask the count comes straight from {@link IndexSearcher#count(Query)},
   * which retrieves no documents. A file mask is matched against file names, which the
   * index cannot filter by, so with one, each matching file's path is read.
   *
   * @param pathScope    DB-relative paths to restrict the count to, or null for all files
   * @param folderPrefix DB-relative folder prefix to restrict the count to, or null for all folders
   * @return the number of matching files, or 0 on error
   */
  public int countMatches(Query query, String fileMask, Set<String> pathScope, String folderPrefix)
  {
    if (searcherMgr == null) return 0;

    Query searchQuery = scopedQuery(query, pathScope, folderPrefix);
    List<PathMatcher> matchers = parseFileMask(fileMask);

    try
    {
      return withSearcher(searcher ->
      {
        int total = searcher.count(searchQuery);

        if (matchers.isEmpty() || (total == 0)) return total;

        StoredFields storedFields = searcher.storedFields();
        int count = 0;

        for (ScoreDoc scoreDoc : searcher.search(searchQuery, total).scoreDocs)
          if (fileNameMatches(readPath(storedFields, scoreDoc.doc), matchers))
            count++;

        return count;
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      return 0;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Counts each file's matches for a Lucene query string; see
   * {@link #countMatchesPerFile(Query, List, IntPredicate)}.
   */
  public Map<String, Integer> countMatchesPerFile(String queryStr, List<String> paths, IntPredicate onProgress) throws ParseException
  {
    return (searcherMgr == null) || (analyzer == null)
      ? Map.of()
      : countMatchesPerFile(parseQuery(analyzer, queryStr), paths, onProgress);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Counts each file's matches from the positions in the index, without reading the files'
   * text, so a whole result list can be counted in a small fraction of the time highlighting
   * it would take. Matches that overlap count once, as in the highlighted passages: with the
   * search keys "Friedrich Nietzsche; ^Nietzsche", an occurrence of "Friedrich Nietzsche" is
   * one match.
   *
   * @param paths      the DB-relative paths of the files to count
   * @param onProgress called with the number of files counted so far, and stops the counting
   *                   by returning false; null for no progress reports
   * @return the match count of each file that is still in the index (of those counted, if the
   *         listener stopped the counting), or an empty map if the index could not be read
   */
  public Map<String, Integer> countMatchesPerFile(Query query, List<String> paths, IntPredicate onProgress)
  {
    if (searcherMgr == null) return Map.of();

    try
    {
      return withSearcher(searcher ->
      {
        Weight weight = searcher.createWeight(countingQuery(searcher, query), ScoreMode.COMPLETE_NO_SCORES, 1f);
        Map<String, Integer> counts = new HashMap<>();

        for (int ndx = 0; ndx < paths.size(); ndx++)
        {
          String path = paths.get(ndx);
          int docID = findDocIDByPath(searcher, path);

          if (docID >= 0)
            counts.put(path, countMatchIntervals(weight, searcher.getLeafContexts(), docID));

          if ((onProgress != null) && (onProgress.test(ndx + 1) == false))
            break;
        }

        return counts;
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      return Map.of();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * A query as {@link #countMatchesPerFile} counts with it, rewritten for one index reader.
   */
  private record CountingQuery(Query query, IndexReader.CacheKey readerKey, Query rewritten) { }

//---------------------------------------------------------------------------

  /**
   * Rewrites a query for {@link #countMatchesPerFile}: its wildcard and prefix parts become
   * the terms they match in the searcher's index, so counting each file takes a few term
   * lookups instead of a walk through the whole term dictionary, which is what a leading
   * wildcard would cost per file. The rewrite is cached for the searcher's index reader, so
   * the batches of one search (the first page, Show More, Show All) look the terms up once;
   * when the index changes, so does the reader, and the terms are looked up again.
   */
  @SuppressWarnings("resource")
  private Query countingQuery(IndexSearcher searcher, Query query) throws IOException
  {
    IndexReader reader = searcher.getIndexReader();
    IndexReader.CacheHelper cacheHelper = reader.getReaderCacheHelper();
    IndexReader.CacheKey readerKey = (cacheHelper == null) ? null : cacheHelper.getKey();
    CountingQuery cached = lastCountingQuery;

    if ((cached != null) && (readerKey != null) && (cached.readerKey() == readerKey) && cached.query().equals(query))
      return cached.rewritten();

    Query rewritten = searcher.rewrite(expandMultiTermQueries(query, reader));

    if (readerKey != null)
      lastCountingQuery = new CountingQuery(query, readerKey, rewritten);

    return rewritten;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Replaces each wildcard or prefix query in a query (at the top level or within a boolean
   * query) with the set of terms it matches in the reader. Span queries are left as they are,
   * since {@link IndexSearcher#rewrite(Query)} already expands their multi-term parts once.
   */
  private static Query expandMultiTermQueries(Query query, IndexReader reader) throws IOException
  {
    if (query instanceof MultiTermQuery multiTermQuery)
    {
      Terms terms = MultiTerms.getTerms(reader, multiTermQuery.getField());
      List<BytesRef> matchedTerms = new ArrayList<>();

      if (terms != null)
      {
        TermsEnum termsEnum = multiTermQuery.getTermsEnum(terms);

        for (BytesRef term = termsEnum.next(); term != null; term = termsEnum.next())
          matchedTerms.add(BytesRef.deepCopyOf(term));
      }

      return matchedTerms.isEmpty()
        ? new MatchNoDocsQuery("No terms match " + multiTermQuery)
        : new TermInSetQuery(multiTermQuery.getField(), matchedTerms);
    }

    if (query instanceof BooleanQuery booleanQuery)
    {
      BooleanQuery.Builder builder = new BooleanQuery.Builder().setMinimumNumberShouldMatch(booleanQuery.getMinimumNumberShouldMatch());

      for (BooleanClause clause : booleanQuery.clauses())
        builder.add(expandMultiTermQueries(clause.query(), reader), clause.occur());

      return builder.build();
    }

    return query;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Counts a document's matches, counting matches that overlap by position once (such as
   * one key's phrase and another key's word within it).
   */
  private static int countMatchIntervals(Weight weight, List<LeafReaderContext> leaves, int docID) throws IOException
  {
    LeafReaderContext leaf = leaves.get(ReaderUtil.subIndex(docID, leaves));
    Matches matches = weight.matches(leaf, docID - leaf.docBase);
    MatchesIterator iterator = (matches == null) ? null : matches.getMatches("content");

    if (iterator == null) return 0;

    List<int[]> intervals = new ArrayList<>();

    while (iterator.next())
      intervals.add(new int[] { iterator.startPosition(), iterator.endPosition() });

    intervals.sort(Comparator.comparingInt((int[] interval) -> interval[0]).thenComparingInt(interval -> interval[1]));

    int count = 0, coveredThrough = -1;

    for (int[] interval : intervals)
    {
      if (interval[0] > coveredThrough)
        count++;

      coveredThrough = Math.max(coveredThrough, interval[1]);
    }

    return count;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Retrieves the full stored content for a document from
   * the Lucene index. Returns null if the path is not found, the content
   * field is missing, or an error occurs.
   *
   * @param relativePath the document path relative to the database root
   * @return the stored content string, or null
   */
  public String getStoredContent(String relativePath)
  {
    if ((searcherMgr == null) || (relativePath == null)) return null;

    try
    {
      return withSearcher(searcher ->
      {
        int docID = findDocIDByPath(searcher, relativePath);

        if (docID < 0) return null;

        return searcher.storedFields().document(docID).get("content");
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      return null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String EXCLUSIONS_FILENAME = "exclusions.json";

  /**
   * Reads the exclusions file. If it cannot be read, nothing is excluded for now, but the file is
   * left as it is and {@link #exclusionsReadError()} says why: saving the same empty lists again
   * writes nothing, and a save of different ones first keeps a copy of the file.
   */
  private void loadExclusions()
  {
    FilePath exclusionsFile = exclusionsFilePath();

    excludedPaths = List.of();
    excludedFileMasksStr = "";
    excludedFileMasks = List.of();
    exclusionsReadError = null;

    if (exclusionsFile.exists() == false)
      return;

    try
    {
      String json = Files.readString(exclusionsFile.toPath(), StandardCharsets.UTF_8);
      JsonObj obj = JsonObj.parseJsonObj(json);

      JsonArray arr = obj.getArray("excludedPaths");
      List<String> paths = (arr == null) ? List.of() : arr.strStream().toList();

      String masksStr = obj.getStrSafe("excludedFileMasks");
      List<PathMatcher> masks = parseFileMask(masksStr);

      excludedPaths = paths;
      excludedFileMasksStr = masksStr;
      excludedFileMasks = masks;
    }
    catch (Exception e)
    {
      exclusionsReadError = getThrowableMessage(e);

      System.out.println("Full-text indexer: failed to load exclusions: " + exclusionsReadError);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public FilePath exclusionsFilePath() { return indexDir.resolve(EXCLUSIONS_FILENAME); }

  /** Why the exclusions file could not be read when the indexer came online, or null if it was read or there is none */
  public String exclusionsReadError()  { return exclusionsReadError; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Drops the entries the current configuration no longer indexes: files under an
   * excluded folder, files matching an excluded file mask, files in the in-app test
   * runners' folders in a debugging session, and files of a type that is no longer
   * indexable, as when a later version drops a type from the set.
   */
  private void purgeEntriesNoLongerIndexable() throws IOException
  {
    Set<String> toPurge = new LinkedHashSet<>();

    for (String relPath : metadataMap.keySet())
    {
      if (isRelPathExcluded(relPath) || isInTestRunnerFolder(relPath) || (hasIndexableExtension(relPath) == false))
        toPurge.add(relPath);

      int lastSlash = relPath.lastIndexOf('/');
      String filename = (lastSlash >= 0) ? relPath.substring(lastSlash + 1) : relPath;

      if (matchesAnyPattern(filename, excludedFileMasks))
        toPurge.add(relPath);
    }

    if (toPurge.isEmpty()) return;

    for (String relPath : toPurge)
      removeFile(relPath);

    commitAndSave();

    System.out.println("Full-text indexer: purged " + toPurge.size() + " entry/entries no longer indexable");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void saveExclusions()
  {
    if (indexDir == null) return;

    JsonObj obj = new JsonObj();
    JsonArray arr = new JsonArray();

    for (String path : excludedPaths)
      arr.add(path);

    obj.put("excludedPaths", arr);

    if (excludedFileMasksStr.isEmpty() == false)
      obj.put("excludedFileMasks", excludedFileMasksStr);

    FilePath exclusionsFile = exclusionsFilePath();

    try
    {
      if ((exclusionsReadError != null) && exclusionsFile.exists())
      {
        // Keep the lists that could not be read instead of replacing them with ones made without them

        FilePath copy = indexDir.resolve("exclusions-unreadable.json");

        for (int num = 2; copy.exists(); num++)
          copy = indexDir.resolve("exclusions-unreadable-" + num + ".json");

        exclusionsFile.copyTo(copy, false);
      }

      exclusionsFile.saveCharSequenceAtomically(obj.toString(), StandardCharsets.UTF_8);
      exclusionsReadError = null;
    }
    catch (IOException e)
    {
      System.out.println("Full-text indexer: failed to save exclusions: " + getThrowableMessage(e));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public List<FilePath> getExcludedPaths()
  {
    return excludedPaths.stream()
                        .map(dbRoot::resolve)
                        .toList();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Sets the excluded folders, saving them only if they changed */
  public void setExcludedPaths(List<FilePath> paths)
  {
    List<String> newPaths = paths.stream()
                                 .map(dbRoot::relativize)
                                 .filter(Objects::nonNull)
                                 .map(rel -> rel.toString().replace('\\', '/'))
                                 .sorted()
                                 .toList();

    if (newPaths.equals(excludedPaths)) return;

    excludedPaths = newPaths;

    saveExclusions();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public String getExcludedFileMasks()
  {
    return excludedFileMasksStr;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Sets the excluded file masks, saving them only if they changed */
  public void setExcludedFileMasks(String masks)
  {
    String newMasksStr = safeStr(masks).strip();

    if (newMasksStr.equals(excludedFileMasksStr)) return;

    excludedFileMasksStr = newMasksStr;
    excludedFileMasks = parseFileMask(excludedFileMasksStr);

    saveExclusions();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds a Lucene query from a semicolon-delimited record search key string.
   * Each key is parsed according to the KeywordBinding anchor conventions:
   * <ul>
   *   <li>{@code ^} prefix: first word is an exact term match</li>
   *   <li>No {@code ^}: first word is a suffix wildcard match ({@code *word}), so
   *       "isotropic" matches "anisotropic", "reductive" matches "nonreductive", etc.</li>
   *   <li>{@code $} suffix: last word is an exact term match</li>
   *   <li>No {@code $}: last word is a prefix match ({@code word*}), so "determinis"
   *       matches "determinism", "determinist", etc.</li>
   *   <li>All middle words are exact term matches</li>
   *   <li>Multiple words: combined as an ordered adjacent phrase via {@link SpanNearQuery}</li>
   *   <li>Multiple keys (separated by {@code ;}): combined as OR via {@link BooleanQuery}</li>
   * </ul>
   * <p>
   * The suffix wildcard on the first word can cause a {@link IndexSearcher.TooManyNestedClauses}
   * exception if the word is very short (e.g., a single letter matches thousands of terms).
   * Callers should catch this and advise the user to add {@code ^} to anchor the first word.
   *
   * @param searchKeyStr the semicolon-delimited search key string (e.g., "Parfit; Derek Parfit")
   * @return the built query, or null if no valid keys are found
   */
  public static Query buildSearchKeyQuery(String searchKeyStr)
  {
    if (strNullOrBlank(searchKeyStr)) return null;

    String[] keys = searchKeyStr.split(";");
    List<Query> clauses = new ArrayList<>();

    for (String rawKey : keys)
    {
      rawKey = rawKey.strip().replace("*", "").replace("?", "");
      if (rawKey.isEmpty()) continue;

      boolean startAnchored = rawKey.startsWith("^");

      if (startAnchored)
        rawKey = rawKey.substring(1);

      boolean endAnchored = rawKey.endsWith("$");

      if (endAnchored)
        rawKey = rawKey.substring(0, rawKey.length() - 1);

      rawKey = rawKey.strip();
      if (rawKey.isEmpty()) continue;

      // Split on hyphens as well as whitespace: the indexer's analyzer
      // tokenizes "self-maintenance" as ["self", "maintenance"], so a
      // hyphenated query like "self-maint" only matches if we split it
      // into the same word sequence the index will resolve against.

      String[] words = rawKey.toLowerCase().split("[\\s\\-]+");

      if (words.length == 0) continue;

      if (words.length == 1)
      {
        clauses.add(buildWordQuery(words[0], startAnchored, endAnchored));
      }
      else
      {
        // Multi-word: SpanNearQuery with slop=0, inOrder=true

        SpanQuery[] spanClauses = new SpanQuery[words.length];

        for (int ndx = 0; ndx < words.length; ndx++)
        {
          boolean isFirst = ndx == 0,
                  isLast  = ndx == words.length - 1;

          Query wordQuery;

          if (isFirst)
            wordQuery = buildWordQuery(words[ndx], startAnchored, true);
          else if (isLast)
            wordQuery = buildWordQuery(words[ndx], true, endAnchored);
          else
            wordQuery = new TermQuery(new Term("content", words[ndx]));

          if (wordQuery instanceof TermQuery tq)
            spanClauses[ndx] = new SpanTermQuery(tq.getTerm());
          else if (wordQuery instanceof SpanQuery sq)
            spanClauses[ndx] = sq;
          else
            spanClauses[ndx] = new SpanMultiTermQueryWrapper<>((MultiTermQuery) wordQuery);
        }

        clauses.add(new SpanNearQuery(spanClauses, 0, true));
      }
    }

    if (clauses.isEmpty()) return null;

    if (clauses.size() == 1) return clauses.getFirst();

    BooleanQuery.Builder builder = new BooleanQuery.Builder();

    for (Query clause : clauses)
      builder.add(clause, BooleanClause.Occur.SHOULD);

    return builder.build();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds a query for a single word based on its anchor constraints.
   *
   * @param word       the lowercase word
   * @param exactStart true if the word must start the token ({@code ^} anchor or non-first position)
   * @param exactEnd   true if the word must end the token ({@code $} anchor or non-last position)
   * @return TermQuery (both exact), PrefixQuery (exact start), WildcardQuery (exact end or neither)
   */
  private static Query buildWordQuery(String word, boolean exactStart, boolean exactEnd)
  {
    if (exactStart && exactEnd)
      return new TermQuery(new Term("content", word));

    if (exactStart)  // prefix match: word*
      return new PrefixQuery(new Term("content", word));

    if (exactEnd)    // suffix match: *word
      return new WildcardQuery(new Term("content", '*' + word));

    // Both open: suffix + prefix: *word*
    return new WildcardQuery(new Term("content", '*' + word + '*'));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Fast search without highlighting. Returns results with null {@code pageMatches},
   * suitable for immediate display while highlighting proceeds in the background.
   *
   * @param queryStr     the Lucene query
   * @param maxResults   maximum number of filtered results to return
   * @param fileMask     comma-separated glob patterns or null/blank for all files
   * @param pathScope    set of relative paths to restrict results to, or null for all files
   * @param folderPrefix relative path prefix to restrict results to, or null for all folders
   * @return batch containing lightweight results and a flag indicating whether more results are available
   */
  public SearchBatch searchLight(String queryStr, int maxResults, String fileMask,
                                 Set<String> pathScope, String folderPrefix) throws ParseException
  {
    return doSearch(null, null, queryStr, maxResults, fileMask, pathScope, folderPrefix, null);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Fast search without highlighting, using a pre-built query (e.g., from search keys).
   */
  public SearchBatch searchLight(Query query, int maxResults, String fileMask,
                                 Set<String> pathScope, String folderPrefix)
  {
    try { return doSearch(null, query, null, maxResults, fileMask, pathScope, folderPrefix, null); }
    catch (ParseException e) { return new SearchBatch(List.of(), false); }  // cannot happen with pre-built query
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Continue a previous light search without highlighting.
   *
   * @param after        the {@link ScoreDoc} from the last result of the previous batch
   * @param queryStr     the same Lucene query string used in the initial search
   * @param maxResults   maximum number of filtered results to return
   * @param fileMask     comma-separated glob patterns or null/blank for all files
   * @param pathScope    set of relative paths to restrict results to, or null for all files
   * @param folderPrefix relative path prefix to restrict results to, or null for all folders
   * @param onProgress   called with the number of results read so far, and stops the search
   *                     by returning false, in which case the batch holds the results read
   *                     so far and reports that more are available; null for no progress reports
   * @return batch containing lightweight results and a flag indicating whether more results are available
   */
  public SearchBatch searchLightAfter(ScoreDoc after, String queryStr, int maxResults, String fileMask,
                                      Set<String> pathScope, String folderPrefix, IntPredicate onProgress) throws ParseException
  {
    return doSearch(after, null, queryStr, maxResults, fileMask, pathScope, folderPrefix, onProgress);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Continue a previous light search without highlighting, using a pre-built query.
   */
  public SearchBatch searchLightAfter(ScoreDoc after, Query query, int maxResults, String fileMask,
                                      Set<String> pathScope, String folderPrefix, IntPredicate onProgress)
  {
    try { return doSearch(after, query, null, maxResults, fileMask, pathScope, folderPrefix, onProgress); }
    catch (ParseException e) { return new SearchBatch(List.of(), false); }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** A file under the database root as a blank-query listing reports it: its DB-relative path
   *  (forward-slash separated, as {@link SearchResult#path()} is) and whether a search can find it. */
  public record ListedFile(String path, FileSearchability searchability) { }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Lists the files a folder- and file-mask-scoped search would consider, whether or not the
   * index holds them: every file under the folder whose name the mask lets through. The list
   * comes from the file registry, not the index, so the files a search cannot find (those
   * reserved for the database, those of other types, those without text, those in excluded
   * folders, those the indexer has not reached yet) are listed too, each saying why. Temporary
   * files are left out, as they are from indexing. Sorted by path.
   *
   * @param folderPrefix DB-relative folder prefix ending in '/', or null for the whole database
   * @param fileMask     comma-separated glob patterns, or null/blank for all files
   */
  public List<ListedFile> listFiles(String folderPrefix, String fileMask)
  {
    if (registry == null) return List.of();

    List<PathMatcher> matchers = parseFileMask(fileMask);
    List<ListedFile> listed = new ArrayList<>();

    for (FilePath filePath : registry.allPaths())
    {
      String relPath = relativePath(filePath);

      if (strNotNullOrEmpty(folderPrefix) && (relPath.startsWith(folderPrefix) == false)) continue;

      if ((fileNameMatches(relPath, matchers) == false) || (isListable(filePath) == false)) continue;

      listed.add(new ListedFile(relPath, searchabilityOf(filePath, relPath)));
    }

    listed.sort(Comparator.comparing(ListedFile::path, FilePath::comparePaths));
    return listed;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The file as a listing reports it (see {@link #listFiles}), or null if it is one a listing
   *  leaves out or the indexer has not been brought online. */
  public ListedFile listFile(FilePath filePath)
  {
    if ((registry == null) || (isListable(filePath) == false)) return null;

    String relPath = relativePath(filePath);
    return new ListedFile(relPath, searchabilityOf(filePath, relPath));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Whether a listing includes the path: a real file that is not a temporary file. The
   *  existence check comes last because it is the one that reads the disk. */
  private boolean isListable(FilePath filePath)
  {
    if (FilePath.isEmpty(filePath) || FilePath.isTemporaryFile(filePath.getNameOnly().toString())) return false;

    return filePath.isFile();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Why a search can or cannot find the file: judged as {@link #isIndexable} judges whether to
   *  index it, and then by what the last attempt to index it came to. */
  private FileSearchability searchabilityOf(FilePath filePath, String relPath)
  {
    if (isReservedFile(filePath))
      return FileSearchability.RESERVED_FILE;

    if (isExcluded(filePath) || matchesAnyPattern(filePath.getNameOnly().toString(), excludedFileMasks))
      return FileSearchability.EXCLUDED;

    String ext = filePath.getExtensionOnly();

    if (strNullOrBlank(ext) || (indexableExtensions().contains(ext.toLowerCase()) == false))
      return FileSearchability.UNSUPPORTED_TYPE;

    FileIndexEntry entry = metadataMap.get(relPath);

    if (entry == null) return FileSearchability.PENDING;

    return switch (entry.status())
    {
      case INDEXED   -> FileSearchability.INDEXED;
      case NO_TEXT   -> FileSearchability.NO_TEXT;
      case FAILED    -> FileSearchability.FAILED;
      case ABANDONED -> FileSearchability.ABANDONED;
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Searches extracted text using a temporary in-memory Lucene index, which guarantees
   * identical search semantics to the main index. Used for pdf.js-extracted converted-PDF
   * text (with page offsets, so hits carry page numbers) and, by the FTS diagnostics tab,
   * for raw Tika text (pass null pageOffsets when the text has no page structure).
   *
   * @param extractedText the full text to search
   * @param pageOffsets   page boundary offsets (same format as the main index), or null if
   *                      the text has no page structure (matches then carry no page number)
   * @param query         the query to run (same query used for the main search)
   * @return list of PageMatch results with offsets aligned to extractedText, or empty list on error
   */
  public static List<SearchResult.PageMatch> searchExtractedText(String extractedText, int[] pageOffsets, Query query)
  {
    if ((extractedText == null) || (query == null)) return List.of();

    try (ByteBuffersDirectory tempDir = new ByteBuffersDirectory();
         Analyzer tempAnalyzer = createAnalyzer())
    {
      try (IndexWriter tempWriter = new IndexWriter(tempDir, new IndexWriterConfig(tempAnalyzer)))
      {
        tempWriter.addDocument(buildLuceneDocument("temp", extractedText, pageOffsets, null));
        tempWriter.commit();
      }

      try (DirectoryReader reader = DirectoryReader.open(tempDir))
      {
        IndexSearcher tempSearcher = new IndexSearcher(reader);

        TopDocs topDocs = tempSearcher.search(query, 1);

        if (topDocs.scoreDocs.length == 0) return List.of();

        PageAwareFormatter formatter = new PageAwareFormatter();
        UnifiedHighlighter highlighter = highlighterBuilder(tempSearcher, tempAnalyzer, formatter).build();

        String pageOffsetsStr = reader.storedFields().document(topDocs.scoreDocs[0].doc).get("pageOffsets");

        SearchResult result = buildResult("temp", pageOffsetsStr, topDocs.scoreDocs[0], query, formatter, highlighter, 10_000);

        return nullSwitch(result.pageMatches(), List.of());
      }
    }
    catch (IOException e)
    {
      logThrowable(e);
      return List.of();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Extracts text from a PDF file via the pdf.js extractor pool, lazily creating
   * the pool if it isn't open yet. Returns the extraction result, or null on failure.
   */
  public ExtractionResult extractPdfText(FilePath filePath)
  {
    return extractViaPdfJS(filePath);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("resource")
  public static Analyzer createAnalyzer()
  {
    return new Analyzer()
    {
      @Override protected TokenStreamComponents createComponents(String fieldName)
      {
        StandardTokenizer tokenizer = new StandardTokenizer();
        return new TokenStreamComponents(tokenizer, new ASCIIFoldingFilter(new LowerCaseFilter(tokenizer)));
      }
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Parses a free-text FTS query with the parser from {@link #createQueryParser(Analyzer)}.
   * Lucene reports most syntax errors as a {@link ParseException}, but a malformed regular
   * expression term (between slashes) comes out of its regex compiler as an
   * IllegalArgumentException. That is a syntax error too, so it is reported the same way,
   * and no caller has to tell the two apart.
   *
   * @param analyzer the analyzer the index was built with
   * @param queryStr the query, passed through unchanged (see {@link #createQueryParser(Analyzer)})
   * @return the parsed query
   * @throws ParseException if the query has a syntax error
   */
  public static Query parseQuery(Analyzer analyzer, String queryStr) throws ParseException
  {
    try
    {
      return createQueryParser(analyzer).parse(queryStr);
    }
    catch (IllegalArgumentException e)
    {
      ParseException parseException = new ParseException("Cannot parse '" + queryStr + "': " + e.getMessage());
      parseException.initCause(e);
      throw parseException;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Builds the {@link QueryParser} behind {@link #parseQuery(Analyzer, String)}, used for
   * all free-text FTS queries: the {@code content} field with AND as the default operator.
   *
   * <p>The caller must pass the query string through unchanged; it must NOT be
   * lowercased first, because that would turn the boolean operators AND/OR/NOT
   * (which Lucene only recognizes in upper case) into ordinary search terms.
   * Case-insensitivity for ordinary words comes from the analyzer's
   * {@link LowerCaseFilter}. The classic {@code QueryParser}, however, passes
   * wildcard/prefix/fuzzy/regexp term strings through unanalyzed, so those are
   * lower-cased here instead, to match the lower-cased index.
   */
  private static QueryParser createQueryParser(Analyzer analyzer)
  {
    QueryParser parser = new QueryParser("content", analyzer)
    {
      @Override protected Query getWildcardQuery(String field, String termStr) throws ParseException
      {
        return super.getWildcardQuery(field, termStr.toLowerCase(Locale.ROOT));
      }

      @Override protected Query getPrefixQuery(String field, String termStr) throws ParseException
      {
        return super.getPrefixQuery(field, termStr.toLowerCase(Locale.ROOT));
      }

      @Override protected Query getFuzzyQuery(String field, String termStr, float minSimilarity) throws ParseException
      {
        return super.getFuzzyQuery(field, termStr.toLowerCase(Locale.ROOT), minSimilarity);
      }

      @Override protected Query getRegexpQuery(String field, String termStr) throws ParseException
      {
        return super.getRegexpQuery(field, termStr.toLowerCase(Locale.ROOT));
      }
    };

    parser.setDefaultOperator(QueryParser.Operator.AND);
    return parser;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Highlights a batch of previously returned light search results. Re-looks up
   * each document by path to get a current doc ID, loads pageOffsets, and runs
   * the {@link UnifiedHighlighter} with the POSTINGS strategy. Passages are
   * sentences, except in a OneNote section, whose passages are runs of whole
   * lines (see {@link #oneNotePassageBreaks}).
   *
   * @param queryStr     the same Lucene query string used in the original search
   * @param lightResults results from {@link #searchLight} with null {@code pageMatches}
   * @param maxPassages  maximum number of highlighted passages per document
   * @return highlighted results with populated {@code pageMatches}; documents
   *         that are no longer in the index are silently skipped
   */
  public List<SearchResult> highlightResults(String queryStr, List<SearchResult> lightResults, int maxPassages) throws ParseException
  {
    return highlightResults(null, queryStr, lightResults, maxPassages);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Highlights a batch of previously returned light search results using a pre-built query.
   * When {@code keyLookup} is non-null (search-key mode), each passage's hit ranges are
   * reshaped by {@link FTSUtil#rescanHitRanges} into one span per keyword occurrence, so a
   * multi-word key reads as a single highlight; otherwise Lucene's per-term offsets are kept.
   */
  public List<SearchResult> highlightResults(Query prebuiltQuery, Function<String, Iterable<Keyword>> keyLookup,
                                             List<SearchResult> lightResults, int maxPassages)
  {
    List<SearchResult> results;

    try { results = highlightResults(prebuiltQuery, (String) null, lightResults, maxPassages); }
    catch (ParseException e) { return List.of(); }  // cannot happen with pre-built query

    if (keyLookup == null) return results;

    List<SearchResult> rescanned = new ArrayList<>(results.size());

    for (SearchResult sr : results)
    {
      List<SearchResult.PageMatch> matches = sr.pageMatches();
      rescanned.add(matches == null
        ? sr
        : new SearchResult(sr.path(), sr.score(), FTSUtil.rescanHitRanges(matches, keyLookup), sr.scoreDoc()));
    }

    return rescanned;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private List<SearchResult> highlightResults(Query prebuiltQuery, String queryStr,
                                              List<SearchResult> lightResults, int maxPassages) throws ParseException
  {
    List<SearchResult> highlighted = new ArrayList<>();

    if ((searcherMgr == null) || (analyzer == null) || lightResults.isEmpty())
      return highlighted;

    Query query = prebuiltQuery != null ? prebuiltQuery : parseQuery(analyzer, queryStr);

    try
    {
      return withSearcher(searcher ->
      {
        PageAwareFormatter formatter = new PageAwareFormatter();

        UnifiedHighlighter highlighter        = highlighterBuilder(searcher, analyzer, formatter).build(),
                           oneNoteHighlighter = highlighterBuilder(searcher, analyzer, formatter).withBreakIterator(FullTextIndexer::oneNotePassageBreaks).build();

        StoredFields storedFields = searcher.storedFields();

        for (SearchResult light : lightResults)
        {
          // Re-lookup by path to get a current doc ID (safe across searcher refreshes)

          int docID = findDocIDByPath(searcher, light.path());

          if (docID < 0) continue;

          Document doc = storedFields.document(docID, Set.of("pageOffsets"));

          ScoreDoc scoreDoc = new ScoreDoc(docID, light.score());
          UnifiedHighlighter fileHighlighter = isOneNoteSection(light.path()) ? oneNoteHighlighter : highlighter;

          highlighted.add(buildResult(light.path(), doc.get("pageOffsets"), scoreDoc, query, formatter, fileHighlighter, maxPassages));
        }

        return highlighted;
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      return highlighted;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private SearchBatch doSearch(ScoreDoc after, Query prebuiltQuery, String queryStr, int maxResults, String fileMask,
                               Set<String> pathScope, String folderPrefix, IntPredicate onProgress) throws ParseException
  {
    List<SearchResult> results = new ArrayList<>();

    if ((searcherMgr == null) || (analyzer == null)) return new SearchBatch(results, false);

    Query query = prebuiltQuery != null ? prebuiltQuery : parseQuery(analyzer, queryStr);

    if (query instanceof MatchNoDocsQuery)
      return new SearchBatch(results, false);

    if ((query instanceof BooleanQuery bq) && bq.clauses().isEmpty())
      return new SearchBatch(results, false);

    Query searchQuery = scopedQuery(query, pathScope, folderPrefix);
    List<PathMatcher> matchers = parseFileMask(fileMask);
    boolean hasMore;

    try
    {
      hasMore = withSearcher(searcher ->
      {
        boolean more = false;

        StoredFields storedFields = searcher.storedFields();

        // Pull batches from Lucene until we have enough filtered results or Lucene is exhausted

        ScoreDoc cursor = after;
        int fetchSize = Math.max(maxResults + 1, 200);  // +1 to detect if more results exist

        while (results.size() < maxResults)
        {
          TopDocs topDocs = (cursor == null)
            ? searcher.search(searchQuery, fetchSize)
            : searcher.searchAfter(cursor, searchQuery, fetchSize);

          if (topDocs.scoreDocs.length == 0) break;

          for (ScoreDoc scoreDoc : topDocs.scoreDocs)
          {
            String path = readPath(storedFields, scoreDoc.doc);

            if (fileNameMatches(path, matchers) == false)
            {
              cursor = scoreDoc;
              continue;
            }

            if (results.size() >= maxResults)
            {
              more = true;
              break;
            }

            results.add(new SearchResult(path, scoreDoc.score, null, scoreDoc));

            cursor = scoreDoc;

            if ((onProgress != null) && (onProgress.test(results.size()) == false))
              return true;  // Stopped by the listener, with results still unread
          }

          if (more || (topDocs.scoreDocs.length < fetchSize))
            break;
        }

        return more;
      });
    }
    catch (IOException e)
    {
      logThrowable(e);
      hasMore = false;
    }

    return new SearchBatch(results, hasMore);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static SearchResult buildResult(String path, String pageOffsetsStr, ScoreDoc scoreDoc,
                                          Query query, PageAwareFormatter formatter,
                                          UnifiedHighlighter highlighter, int maxPassages) throws IOException
  {
    formatter.setPageOffsets(decodePageOffsets(pageOffsetsStr));
    formatter.lastResult = List.of();

    TopDocs singleDoc = new TopDocs(new TotalHits(1, TotalHits.Relation.EQUAL_TO), new ScoreDoc[] { scoreDoc });

    highlighter.highlight("content", query, singleDoc, maxPassages);

    return new SearchResult(path, scoreDoc.score, formatter.getLastResult(), scoreDoc);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The settings every highlighter here shares: the formatter that collects each passage with
   *  its page and hits, and no limit on how far into a document the hits are looked for. */
  private static UnifiedHighlighter.Builder highlighterBuilder(IndexSearcher searcher, Analyzer analyzer, PageAwareFormatter formatter)
  {
    return UnifiedHighlighter.builder(searcher, analyzer)
      .withFormatter(formatter)
      .withMaxLength(Integer.MAX_VALUE - 1);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Where the passages of a OneNote section break: only at line ends, with lines joined until a
   * passage is at least {@link #ONENOTE_PASSAGE_MIN_LENGTH} characters long and its hit near the
   * middle. A section's text holds one paragraph, or one string found in the file, per line, and
   * hardly any sentence ends, so the sentence passages other files get could span most of it.
   */
  private static BreakIterator oneNotePassageBreaks()
  {
    return LengthGoalBreakIterator.createMinLength(new CustomSeparatorBreakIterator('\n'), ONENOTE_PASSAGE_MIN_LENGTH, 0.5f);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @SuppressWarnings("resource")
  private static List<PathMatcher> parseFileMask(String fileMask)
  {
    if (strNullOrBlank(fileMask)) return List.of();

    // Lowercase each glob (and the filename, in matchesAnyPattern) so mask matching, for both
    // exclusions and search file masks, is case-insensitive and identical on every platform.
    // PathMatcher glob matching otherwise follows the filesystem's case sensitivity
    // (case-insensitive on Windows, case-sensitive on Linux), so the same pattern in a shared
    // database would match different files per machine.

    return Arrays.stream(fileMask.split(","))
                 .map(String::trim)
                 .filter(p -> p.isEmpty() == false)
                 .map(p -> FileSystems.getDefault().getPathMatcher("glob:" + p.toLowerCase(Locale.ROOT)))
                 .toList();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Whether a search's file mask lets a file through, judged by the file name in its
   *  DB-relative path; with no patterns, every file gets through. */
  private static boolean fileNameMatches(String path, List<PathMatcher> matchers)
  {
    return matchers.isEmpty() || matchesAnyPattern(Path.of(path).getFileName().toString(), matchers);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Restricts a query to a search scope at the Lucene level: to the given DB-relative paths
   * (a record-query scope) if there are any, or else to a folder. With neither, the query is
   * returned as it is. The file mask is not applied here, since the index cannot filter by
   * file name; see {@link #fileNameMatches}.
   */
  private static Query scopedQuery(Query query, Set<String> pathScope, String folderPrefix)
  {
    if (collEmpty(pathScope) == false)
    {
      List<BytesRef> terms = pathScope.stream().map(BytesRef::new).toList();

      return new BooleanQuery.Builder()
        .add(query, BooleanClause.Occur.MUST)
        .add(new TermInSetQuery("path", terms), BooleanClause.Occur.FILTER)
        .build();
    }

    if (strNotNullOrEmpty(folderPrefix))
    {
      return new BooleanQuery.Builder()
        .add(query, BooleanClause.Occur.MUST)
        .add(new PrefixQuery(new Term("path", folderPrefix)), BooleanClause.Occur.FILTER)
        .build();
    }

    return query;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void fireStatusListener()
  {
    Runnable listener = statusListener;
    if (listener != null)
      Platform.runLater(listener);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private String buildMetadataJson()
  {
    JsonArray arr = new JsonArray();

    for (Map.Entry<String, FileIndexEntry> entry : metadataMap.entrySet())
      arr.add(entry.getValue().toJson(entry.getKey()));

    JsonObj root = new JsonObj();

    // The configuration the (non-stale) entries were built under; loadMetadata
    // compares it against the current one to work out which entries a change affects

    root.put(BUILT_UNDER_KEY, currentManifest.toJson());
    root.put("files", arr);

    return root.toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private void writeMetadataSnapshot(String json) throws IOException
  {
    indexDir.resolve(METADATA_FILENAME).saveCharSequenceAtomically(json, StandardCharsets.UTF_8);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * @param storedManifest the manifest file as the previous session left it, or {@code null} if there was none
   */
  private void loadMetadata(IndexManifest storedManifest)
  {
    FilePath metadataFile = indexDir.resolve(METADATA_FILENAME);

    if (metadataFile.exists() == false) return;

    try
    {
      String json = Files.readString(metadataFile.toPath(), StandardCharsets.UTF_8);
      JsonObj root = JsonObj.parseJsonObj(json);
      JsonArray files = root.getArray("files");

      if (files == null) return;

      // The snapshot records the manifest its entries were built under. The entries
      // that a difference from the current configuration affects are loaded as stale:
      // still searchable, but due for re-extraction. That is every entry when a shared
      // setting changed or when what the snapshot was built under cannot be
      // established, and only one extractor's entries when just that extractor's
      // version changed. Apart from that, each entry's own persisted flag is honored,
      // which is what lets an interrupted re-extraction pass resume.

      JsonObj builtUnderObj = root.getObj(BUILT_UNDER_KEY);
      boolean legacySnapshot = builtUnderObj == null;

      IndexManifest builtUnder = legacySnapshot ? IndexManifest.forLegacySnapshot(storedManifest, root.getStrSafe(LEGACY_CONFIG_HASH_KEY)) : IndexManifest.fromJson(builtUnderObj);

      IndexManifest.StaleScope staleScope = currentManifest.staleScopeSince(builtUnder);

      if (staleScope.isNothing() == false)
        System.out.println("Full-text indexer: indexing configuration changed (" + currentManifest.describeDifferences(builtUnder) + ')');

      int failedCount = 0, noTextCount = 0, abandonedCount = 0, staleCount = 0;

      for (JsonObj obj : files.getObjs())
      {
        String path = obj.getStr("path");

        if (path != null)
        {
          FileIndexEntry entry = FileIndexEntry.fromJson(obj, legacySnapshot);

          if (staleScope.includes(entry.extractorKind()))
            entry = entry.asStale();

          metadataMap.put(path, entry);

          if (entry.stale())
            staleCount++;

          if (entry.status() == NO_TEXT)
          {
            extractionFailures.add(path);
            noTextCount++;
          }
          else if (entry.status() == ABANDONED)
          {
            // Treated like NO_TEXT: a permanently-skipped file. Add to the skip
            // set so it is not retried. It only gets a fresh attempt if it changes
            // on disk (which resets it to FAILED) or the index is rebuilt.

            extractionFailures.add(path);
            abandonedCount++;
          }
          else if (entry.status() == FAILED)
          {
            // Don't add to extractionFailures: FAILED entries get a fresh
            // retry during the next initial build (the file may have been
            // transiently locked by a virus scanner, Dropbox sync, etc.).
            // If the retry fails again, indexFile() re-adds to the set.

            failedCount++;
          }
        }
      }

      System.out.println("Full-text indexer: loaded metadata for " + metadataMap.size()
        + " files (" + noTextCount + " no text, " + failedCount + " previously failed, " + abandonedCount + " abandoned)");

      if (staleCount > 0)
        System.out.println("Full-text indexer: " + staleCount + " entr" + (staleCount == 1 ? "y is" : "ies are")
          + " from an older indexing configuration and will be re-extracted in place; the index remains searchable meanwhile");

      // Rewrite a snapshot that does not record its manifest in the current form right
      // away, while the manifest file that was needed to interpret it still exists
      // (see bringOnline). The stale flags just worked out are persisted with it.

      if (legacySnapshot)
      {
        try
        {
          writeMetadataSnapshot(buildMetadataJson());
        }
        catch (IOException e)
        {
          // The entries are loaded all the same; the next periodic save tries again

          System.out.println("Full-text indexer: failed to rewrite the metadata snapshot in the current form: " + getThrowableMessage(e));
        }
      }
    }
    catch (Exception e)
    {
      System.out.println("Full-text indexer: failed to load metadata, will re-index");
      logThrowable(e);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

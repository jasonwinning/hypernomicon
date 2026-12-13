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

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.security.MessageDigest;
import java.util.*;
import java.util.function.Consumer;
import java.util.function.Predicate;

import org.junit.jupiter.api.*;
import org.junit.jupiter.api.io.TempDir;

import static org.hypernomicon.fts.FileSearchability.*;
import static org.hypernomicon.model.AbstractHyperDB.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.TestUtil.*;

import static org.junit.jupiter.api.Assertions.*;

import org.apache.lucene.search.Query;
import org.apache.tika.metadata.Metadata;
import org.apache.tika.metadata.TikaCoreProperties;

import org.hypernomicon.fts.FullTextIndexer.*;
import org.hypernomicon.fts.FullTextIndexer.SearchResult.PageMatch;
import org.hypernomicon.model.TestHyperDB;
import org.hypernomicon.model.searchKeys.SearchKeys;
import org.hypernomicon.util.file.*;
import org.hypernomicon.util.json.JsonArray;
import org.hypernomicon.util.json.JsonObj;

//---------------------------------------------------------------------------

/**
 * Tests for the index lifecycle of {@link FullTextIndexer}, focused on the in-place
 * reindex behavior: when the indexing configuration changes (schema version bump,
 * analyzer change, library upgrade), the existing index is NOT wiped. Instead, every
 * metadata entry is loaded as stale and each file is re-extracted in place while the
 * old index contents remain searchable. The per-file stale flags are persisted with
 * the metadata snapshot, so an interrupted reindex resumes where it left off rather
 * than starting over. An upgrade of one text extractor is narrower: only the entries
 * that extractor produced go stale.
 * <p>
 * The tests drive real filesystem sessions (plain-text files, so extraction goes
 * through Tika with no pdf.js/Chromium involvement) and observe re-extraction via a
 * content swap that preserves the file's mtime and size: only a bypass of the
 * unchanged-file skip can pick up the new content.
 */
class FullTextIndexerTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final int SCHEMA_V1 = 1, SCHEMA_V2 = 2,

                           ONENOTE_HEADER_LENGTH       = 1024,
                           ONENOTE_HEADER_GUIDS_LENGTH = 64;   // The four GUIDs that open the header

  private static final String METADATA_FILENAME = "metadata.json",
                              MANIFEST_FILENAME = "index-manifest.json";

  @TempDir Path tempDir;

  private Path dbRoot, indexDir;
  private RegistryAccessor registry;
  private FullTextIndexer indexer;
  private Predicate<FilePath> protectedFiles = _ -> false;  // Stands in for the database's protected-file check

//---------------------------------------------------------------------------

  /** This class activates the FilePathRegistry for its own roots; the shared
   *  TestHyperDB session (possibly opened by an earlier test class in the same
   *  JVM) owns the registry otherwise, and populateForTesting refuses to run
   *  while it is online. instance() reopens it for any later test class. */
  @BeforeAll static void closeSharedTestDB()
  {
    TestHyperDB.closeIfOpen();
  }

  @BeforeEach void setUp() throws IOException
  {
    dbRoot   = Files.createDirectory(tempDir.resolve("db"));
    indexDir = Files.createDirectory(tempDir.resolve("index"));
  }

  @AfterEach void tearDown()
  {
    if (indexer != null)
    {
      indexer.close();
      indexer = null;
    }

    FilePathRegistryTestHelper.deactivate();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private Path writeDbFile(String name, String content) throws IOException
  {
    Path file = dbRoot.resolve(name);
    Files.writeString(file, content, StandardCharsets.UTF_8);
    return file;
  }

//---------------------------------------------------------------------------

  private Path writeDbFile(String name, byte[] content) throws IOException
  {
    Path file = dbRoot.resolve(name);
    Files.write(file, content);
    return file;
  }

//---------------------------------------------------------------------------

  /** The header of a OneNote section as far as Tika's type detection and format routing read
   *  it (the section type GUID, any file GUID, a nil legacy version so that the parser takes
   *  its 2010-format tree walk, the .one format GUID, zeros for the rest), at the given length,
   *  followed by the two texts, one as ASCII and one as UTF-16LE. With the whole header, the
   *  parser cannot read a structure from the zeroed header pointers and falls back to a string
   *  dump of its own; with the header cut short after its GUIDs, the parser throws. */
  private static byte[] oneNoteSectionTheParserRejects(int headerLength, String asciiText, String utf16Text)
  {
    byte[] asciiBytes = asciiText.getBytes(StandardCharsets.US_ASCII),
           utf16Bytes = utf16Text.getBytes(StandardCharsets.UTF_16LE);

    HexFormat hex = HexFormat.of();

    ByteBuffer buf = ByteBuffer.allocate(headerLength + asciiBytes.length + 4 + utf16Bytes.length + 4);

    buf.put(hex.parseHex("E4525C7B8CD8A74DAEB15378D02996D3"))   // guidFileType: a OneNote section
       .put(hex.parseHex("00112233445566778899AABBCCDDEEFF"))   // guidFile
       .put(new byte[16])                                       // guidLegacyFileVersion: nil
       .put(hex.parseHex("3FDD9A101B91F549A5D01791EDC8AED8"));  // guidFileFormat: .one

    buf.position(headerLength);

    buf.put(asciiBytes).put(new byte[4])
       .put(utf16Bytes).put(new byte[4]);

    return buf.array();
  }

//---------------------------------------------------------------------------

  /** Metadata holding the given warnings, as Tika's parsers record them. */
  private static Metadata metadataWithWarnings(String... warnings)
  {
    Metadata metadata = new Metadata();

    for (String warning : warnings)
      metadata.add(TikaCoreProperties.TIKA_META_EXCEPTION_WARNING, warning);

    return metadata;
  }

//---------------------------------------------------------------------------

  /** Activates the registry with the db root itself pre-interned alongside the files,
   *  mirroring production populate(), whose walk interns the root directory. Without
   *  this, FilePath.of(dbRoot) misses the registry's normalized-key tier and falls into
   *  the toRealPath tier, which on macOS resolves the JUnit temp dir through the
   *  /var -> /private/var symlink, a different identity space than the raw-interned
   *  files, making the indexer's relativePath() produce ../-style keys. */
  private void activateRegistry(Path... files)
  {
    Path[] paths = new Path[files.length + 1];
    paths[0] = dbRoot;
    System.arraycopy(files, 0, paths, 1, files.length);

    registry = FilePathRegistryTestHelper.activateForTesting(dbRoot, paths);
  }

//---------------------------------------------------------------------------

  /** Opens a session: creates a fresh indexer instance (as a new application launch
   *  would) and brings it online under the given schema version. */
  private FullTextIndexer openSession(int schemaVersion) throws IOException
  {
    return openSession(schemaVersion, null, null);
  }

//---------------------------------------------------------------------------

  /** Opens a session in which one extractor reports the given version instead of
   *  its real one, as it would after an upgrade of that extractor. */
  private FullTextIndexer openSession(int schemaVersion, ExtractorKind upgradedKind, String upgradedVersion) throws IOException
  {
    return openSession(schemaVersion, upgradedKind, upgradedVersion, null);
  }

//---------------------------------------------------------------------------

  /** Opens a session whose live set of indexable file types is the given one instead of
   *  the production set, as a later version that indexes another type would have. */
  private FullTextIndexer openSession(int schemaVersion, Set<String> indexableExtensions) throws IOException
  {
    return openSession(schemaVersion, null, null, indexableExtensions);
  }

//---------------------------------------------------------------------------

  /** Opens a session as a debugging session would, in which the in-app test runners' folders are reserved. */
  private FullTextIndexer openDebuggingSession(int schemaVersion) throws IOException
  {
    return openSession(schemaVersion, null, null, null, true);
  }

//---------------------------------------------------------------------------

  private FullTextIndexer openSession(int schemaVersion, ExtractorKind upgradedKind, String upgradedVersion, Set<String> indexableExtensions) throws IOException
  {
    return openSession(schemaVersion, upgradedKind, upgradedVersion, indexableExtensions, false);
  }

//---------------------------------------------------------------------------

  private FullTextIndexer openSession(int schemaVersion, ExtractorKind upgradedKind, String upgradedVersion, Set<String> indexableExtensions, boolean debugging) throws IOException
  {
    indexer = new FullTextIndexer();
    indexer.setSchemaVersionForTesting(schemaVersion);

    if (upgradedKind != null)
      indexer.setExtractorVersionForTesting(upgradedKind, upgradedVersion);

    if (indexableExtensions != null)
      indexer.setIndexableExtensionsForTesting(indexableExtensions);

    if (debugging)
      indexer.setTestRunnerFoldersReservedForTesting(true);

    indexer.bringOnline(FilePath.of(dbRoot), FilePath.of(indexDir), registry, protectedFiles);
    return indexer;
  }

//---------------------------------------------------------------------------

  private void closeSession()
  {
    indexer.close();
    indexer = null;
  }

//---------------------------------------------------------------------------

  private static void buildAndAwait(FullTextIndexer indexer) throws Exception
  {
    indexer.startIndexing(1);
    awaitTrue(() -> indexer.getState() == IndexerState.MAINTAINING, "initial build should complete");
  }

//---------------------------------------------------------------------------

  /** Whether a search for {@code queryStr} returns the given relative path. */
  private static boolean found(FullTextIndexer indexer, String queryStr, String relPath) throws Exception
  {
    return indexer.searchLight(queryStr, 10, null, null, null).results().stream()
      .anyMatch(result -> result.path().equals(relPath));
  }

//---------------------------------------------------------------------------

  /** Replaces the file's content while restoring its mtime and preserving its size,
   *  so the unchanged-file skip cannot tell that anything happened. Only a
   *  re-extraction that bypasses the skip can surface the new content. */
  private static void swapContentPreservingIdentity(Path file, String newContent) throws IOException
  {
    FileTime mtime = Files.getLastModifiedTime(file);
    long size = Files.size(file);

    Files.writeString(file, newContent, StandardCharsets.UTF_8);

    assertEquals(size, Files.size(file), "test content swap must preserve file size");
    Files.setLastModifiedTime(file, mtime);
  }

//---------------------------------------------------------------------------

  /** Parses the metadata snapshot, applies the edit, and writes it back. Used to
   *  fabricate legacy and mid-reindex snapshot states. */
  private void editMetadata(Consumer<JsonObj> edit) throws Exception
  {
    Path metadataPath = indexDir.resolve(METADATA_FILENAME);

    JsonObj root = JsonObj.parseJsonObj(Files.readString(metadataPath, StandardCharsets.UTF_8));
    edit.accept(root);

    Files.writeString(metadataPath, root.toString(), StandardCharsets.UTF_8);
  }

//---------------------------------------------------------------------------

  private static JsonObj entryFor(JsonObj metadataRoot, String relPath)
  {
    return metadataRoot.getArray("files").objStream()
      .filter(obj -> relPath.equals(obj.getStr("path")))
      .findFirst().orElseThrow(() -> new AssertionError("no metadata entry for " + relPath));
  }

//---------------------------------------------------------------------------

  private JsonObj readMetadata() throws Exception
  {
    return JsonObj.parseJsonObj(Files.readString(indexDir.resolve(METADATA_FILENAME), StandardCharsets.UTF_8));
  }

//---------------------------------------------------------------------------

  /**
   * Rewrites the index directory's files into the form version 1.36 (and 1.36.1, which
   * shipped the same indexing code and configuration) left them in.
   * That version stamped the metadata snapshot with a hash of the whole configuration
   * (including the list of indexable extensions) and did not record which extractor
   * handled each file; the configuration itself was only in the manifest file, which
   * had no pdf.js version. The hash is computed here independently, with the formula
   * that version used.
   *
   * @param tikaVersion the Tika version to claim the index was built with, or null for the real one
   * @param extensions  the indexable extensions to claim, or null for the real ones
   */
  private void rewriteIndexFilesAsVersion136(String tikaVersion, List<String> extensions) throws Exception
  {
    Path manifestPath = indexDir.resolve(MANIFEST_FILENAME);
    JsonObj manifest = JsonObj.parseJsonObj(Files.readString(manifestPath, StandardCharsets.UTF_8));

    manifest.put("manifestFormatVersion", Long.valueOf(1));
    manifest.remove("pdfjsVersion");

    if (tikaVersion != null)
      manifest.put("tikaVersion", tikaVersion);

    if (extensions != null)
    {
      JsonArray extArr = new JsonArray();
      extensions.forEach(extArr::add);
      manifest.put("indexableExtensions", extArr);
    }

    String canonical = "indexSchemaVersion=" + manifest.getLong("indexSchemaVersion", -1)
                     + "|analyzerClass=" + manifest.getStr("analyzerClass")
                     + "|indexableExtensions=" + String.join(",", manifest.getArray("indexableExtensions").strStream().toList())
                     + "|luceneVersion=" + manifest.getStr("luceneVersion")
                     + "|tikaVersion=" + manifest.getStr("tikaVersion"),

           configHash = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(canonical.getBytes(StandardCharsets.UTF_8)));

    manifest.put("configHash", configHash);
    Files.writeString(manifestPath, manifest.toString(), StandardCharsets.UTF_8);

    editMetadata(root ->
    {
      root.remove("builtUnder");
      root.put("configHash", configHash);
      root.getArray("files").objStream().forEach(entry -> entry.remove("extractor"));
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Test void schemaChangeReindexesInPlaceWhileStayingSearchable() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    // The snapshot should record the configuration its entries were built under, and
    // which extractor handled each file

    JsonObj metadataRoot = readMetadata();
    assertEquals(SCHEMA_V1, metadataRoot.getObj("builtUnder").getLong("indexSchemaVersion", -1), "metadata snapshot should record the manifest it was built under");
    assertEquals("tika", entryFor(metadataRoot, "a.txt").getStr("extractor"), "a plain-text file is extracted by Tika");

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    openSession(SCHEMA_V2);

    // The old index must remain searchable across the config change, before any re-extraction

    assertTrue(found(indexer, "alpha", "a.txt"), "index should stay searchable after a schema change, not be wiped");
    assertTrue(indexer.getStatistics().contains("Awaiting re-extraction after configuration change: 1"));

    buildAndAwait(indexer);
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "stale file should be re-extracted despite unchanged mtime and size");
    assertFalse(found(indexer, "alpha", "a.txt"), "re-extraction should replace the old document");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void unchangedConfigurationSkipsUnchangedFiles() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    buildAndAwait(openSession(SCHEMA_V1));

    // Reopen before judging: the build reports completion before its final commit
    // refreshes the searcher, so only a fresh session shows the durable index

    closeSession();
    openSession(SCHEMA_V1);

    assertTrue (found(indexer, "alpha", "a.txt"), "unchanged file should keep its existing document");
    assertFalse(found(indexer, "bravo", "a.txt"), "unchanged file should not have been re-extracted");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void addingAnIndexableExtensionDoesNotReextractExistingEntries() throws Exception
  {
    Path txtFile  = writeDbFile("a.txt",  "alpha alpha alpha"),
         textFile = writeDbFile("b.text", "charlie charlie charlie");  // plain text under a type the first session does not index

    activateRegistry(txtFile, textFile);

    buildAndAwait(openSession(SCHEMA_V1, Set.of("txt")));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the txt file");

    assertFalse(indexer.isFileIndexed(FilePath.of(textFile)), "a file whose type is outside the live set is not indexed");
    closeSession();

    swapContentPreservingIdentity(txtFile, "bravo bravo bravo");

    openSession(SCHEMA_V1, Set.of("txt", "text"));

    // Only the list of indexable types differs between the sessions: nothing is stale

    assertFalse(indexer.getStatistics().contains("Awaiting re-extraction"), indexer.getStatistics());

    buildAndAwait(indexer);

    awaitTrue(() -> found(indexer, "charlie", "b.text"), "the build should pick up the newly indexable file");

    // Checked only now: the build reports MAINTAINING before its final commit refreshes the
    // searcher, and the new file becoming searchable is what proves that refresh has happened

    assertTrue (found(indexer, "alpha", "a.txt"), "an entry indexed before the change keeps its document");
    assertFalse(found(indexer, "bravo", "a.txt"), "an entry indexed before the change is not re-extracted");
    assertTrue (indexer.isFileIndexed(FilePath.of(textFile)), "the File Manager's search item gate sees the new entry");

    closeSession();

    JsonObj metadataRoot = readMetadata();

    assertEquals("tika", entryFor(metadataRoot, "b.text").getStr("extractor"));
    assertTrue(metadataRoot.getObj("builtUnder").getArray("indexableExtensions").strStream().anyMatch("text"::equals),
               "the snapshot records the set it was built under");
  }

//---------------------------------------------------------------------------

  @Test void removingAnIndexableExtensionDropsItsEntriesWhenTheIndexComesOnline() throws Exception
  {
    Path txtFile  = writeDbFile("a.txt",  "alpha alpha alpha"),
         textFile = writeDbFile("b.text", "charlie charlie charlie");

    activateRegistry(txtFile, textFile);

    buildAndAwait(openSession(SCHEMA_V1, Set.of("txt", "text")));
    awaitTrue(() -> found(indexer, "charlie", "b.text"), "initial build should index both files");
    closeSession();

    openSession(SCHEMA_V1, Set.of("txt"));

    // No build has run in this session: bringing the index online is what drops the entry

    assertFalse(indexer.isFileIndexed(FilePath.of(textFile)), "an entry whose type left the live set is dropped");
    assertFalse(found(indexer, "charlie", "b.text"), "a search no longer finds the dropped entry");
    assertTrue (found(indexer, "alpha", "a.txt"), "an entry whose type is still indexable keeps its document");
    assertFalse(indexer.getStatistics().contains("Awaiting re-extraction"), indexer.getStatistics());

    closeSession();

    assertFalse(readMetadata().getArray("files").objStream().anyMatch(obj -> "b.text".equals(obj.getStr("path"))),
                "the snapshot no longer holds the dropped entry");
  }

//---------------------------------------------------------------------------

  @Test void oneNoteSectionTheParserRejectsIsIndexedFromItsStrings() throws Exception
  {
    Path file = writeDbFile("notes.one", oneNoteSectionTheParserRejects(ONENOTE_HEADER_LENGTH, "charlie", "foxtrot foxtrot foxtrot"));
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "foxtrot", "notes.one"), "the UTF-16 strings of a section the parser rejects should be indexed");

    assertTrue(found(indexer, "charlie", "notes.one"), "a one-word ASCII entry should be indexed too, which the parser's own string dump drops");
    assertTrue(indexer.isFileIndexed(FilePath.of(file)), "the section counts as indexed, not as failed");

    closeSession();

    assertEquals("tika", entryFor(readMetadata(), "notes.one").getStr("extractor"));
  }

//---------------------------------------------------------------------------

  @Test void oneNoteSectionWhoseHeaderIsCutShortIsIndexedFromItsStrings() throws Exception
  {
    Path file = writeDbFile("notes.one", oneNoteSectionTheParserRejects(ONENOTE_HEADER_GUIDS_LENGTH, "charlie", "foxtrot foxtrot foxtrot"));
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "foxtrot", "notes.one"), "the UTF-16 strings of a section whose header the parser cannot read should be indexed");

    assertTrue(found(indexer, "charlie", "notes.one"), "its one-word ASCII entry should be indexed too");
    assertTrue(indexer.isFileIndexed(FilePath.of(file)), "the section counts as indexed, not as failed");
  }

//---------------------------------------------------------------------------

  @Test void oneNoteWarningsThatTextWasLeftOutAreRecognized()
  {
    assertTrue (FullTextIndexer.tikasOneNoteTextIsIncomplete(metadataWithWarnings("OneNote parse failed; falling back to legacy text dump")),
                "a fallback to the parser's own string dump leaves one-word entries out");
    assertTrue (FullTextIndexer.tikasOneNoteTextIsIncomplete(metadataWithWarnings("alpha bravo", "OneNote parse stopped early; output is partial")),
                "a walk that stopped partway leaves the rest of the section out");
    assertFalse(FullTextIndexer.tikasOneNoteTextIsIncomplete(metadataWithWarnings("alpha bravo")),
                "another warning says nothing about the section's text");
    assertFalse(FullTextIndexer.tikasOneNoteTextIsIncomplete(metadataWithWarnings()),
                "a section read without warnings was read in full");
  }

//---------------------------------------------------------------------------

  @Test void snapshotWithNoRecordOfItsConfigurationIsTreatedAsStale() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    // A snapshot that says nothing about the configuration it was built under (as
    // written by the first version with full-text search): every entry must be
    // treated as stale and re-extracted in place

    editMetadata(root -> root.remove("builtUnder"));

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "entries from a legacy snapshot should be re-extracted");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void tikaUpgradeReextractsOnlyWhatTikaExtracted() throws Exception
  {
    Path fileA = writeDbFile("a.txt", "alpha alpha alpha"),
         fileB = writeDbFile("b.txt", "gamma gamma gamma");

    activateRegistry(fileA, fileB);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt") && found(indexer, "gamma", "b.txt"), "initial build should index both files");
    closeSession();

    // Relabel b.txt's entry as one that pdf.js produced, which stands in for a PDF
    // without bringing a browser into the test

    editMetadata(root -> entryFor(root, "b.txt").put("extractor", "pdfjs"));

    swapContentPreservingIdentity(fileA, "bravo bravo bravo");
    swapContentPreservingIdentity(fileB, "delta delta delta");

    openSession(SCHEMA_V1, ExtractorKind.TIKA, "a newer Tika");

    assertTrue(indexer.getStatistics().contains("Awaiting re-extraction after configuration change: 1"), indexer.getStatistics());

    buildAndAwait(indexer);
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "an entry Tika produced should be re-extracted after a Tika upgrade");

    assertTrue (found(indexer, "gamma", "b.txt"), "an entry pdf.js produced should keep its existing document after a Tika upgrade");
    assertFalse(found(indexer, "delta", "b.txt"), "an entry pdf.js produced should not be re-extracted after a Tika upgrade");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void pdfjsUpgradeReextractsOnlyWhatPdfjsExtracted() throws Exception
  {
    Path fileA = writeDbFile("a.txt", "alpha alpha alpha"),
         fileB = writeDbFile("b.txt", "gamma gamma gamma");

    activateRegistry(fileA, fileB);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt") && found(indexer, "gamma", "b.txt"), "initial build should index both files");
    closeSession();

    editMetadata(root -> entryFor(root, "b.txt").put("extractor", "pdfjs"));

    swapContentPreservingIdentity(fileA, "bravo bravo bravo");
    swapContentPreservingIdentity(fileB, "delta delta delta");

    openSession(SCHEMA_V1, ExtractorKind.PDFJS, "a newer pdf.js");

    assertTrue(indexer.getStatistics().contains("Awaiting re-extraction after configuration change: 1"), indexer.getStatistics());

    buildAndAwait(indexer);
    awaitTrue(() -> found(indexer, "delta", "b.txt"), "an entry pdf.js produced should be re-extracted after a pdf.js upgrade");

    assertTrue (found(indexer, "alpha", "a.txt"), "an entry Tika produced should keep its existing document after a pdf.js upgrade");
    assertFalse(found(indexer, "bravo", "a.txt"), "an entry Tika produced should not be re-extracted after a pdf.js upgrade");

    closeSession();

    // The re-extraction records the extractor that really handled the file

    assertEquals("tika", entryFor(readMetadata(), "b.txt").getStr("extractor"));
  }

//---------------------------------------------------------------------------

  @Test void snapshotFromVersion136CarriesOverWithoutReextraction() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    // The extension list differs from the current one, as it does once a later
    // version makes another file type indexable

    rewriteIndexFilesAsVersion136(null, List.of("pdf", "txt"));

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    openSession(SCHEMA_V1);

    assertFalse(indexer.getStatistics().contains("Awaiting re-extraction"), indexer.getStatistics());

    // The snapshot is rewritten in the current form as soon as it has been read, not
    // at the next periodic save: from here on the manifest file no longer matches the
    // old snapshot, so a session that ended before a save would otherwise leave every
    // entry stale at the next launch

    JsonObj metadataRoot = readMetadata();

    assertNotNull(metadataRoot.getObj("builtUnder"), "the snapshot should be rewritten with the manifest it was built under");
    assertFalse(metadataRoot.containsKey("configHash"));
    assertEquals("tika", entryFor(metadataRoot, "a.txt").getStr("extractor"), "the extractor should be inferred from the extension");

    buildAndAwait(indexer);

    // Reopen before judging: the build reports completion before its final commit
    // refreshes the searcher, so only a fresh session shows the durable index

    closeSession();
    openSession(SCHEMA_V1);

    assertTrue (found(indexer, "alpha", "a.txt"), "an entry carried over from version 1.36 should keep its existing document");
    assertFalse(found(indexer, "bravo", "a.txt"), "an entry carried over from version 1.36 should not be re-extracted");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void snapshotFromVersion136BuiltWithAnotherTikaMarksOnlyNonPdfEntriesStale() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    rewriteIndexFilesAsVersion136("an older Tika", null);

    // An entry for a PDF, which the extension identifies as pdf.js's. There is no such
    // file, and indexing is never started in this session, so nothing looks for it.

    editMetadata(root ->
    {
      JsonObj pdfEntry = entryFor(root, "a.txt").deepCopy();
      pdfEntry.put("path", "b.pdf");
      root.getArray("files").add(pdfEntry);
    });

    openSession(SCHEMA_V1);

    assertTrue(indexer.getStatistics().contains("Awaiting re-extraction after configuration change: 1"), indexer.getStatistics());

    closeSession();

    JsonObj metadataRoot = readMetadata();

    assertTrue (entryFor(metadataRoot, "a.txt").getBoolean("stale", false));
    assertFalse(entryFor(metadataRoot, "b.pdf").getBoolean("stale", false));
    assertEquals("pdfjs", entryFor(metadataRoot, "b.pdf").getStr("extractor"));
  }

//---------------------------------------------------------------------------

  @Test void snapshotFromVersion136ThatDoesNotMatchTheManifestFileIsTreatedAsStale() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    rewriteIndexFilesAsVersion136(null, null);

    // The manifest file no longer describes what the snapshot was built under

    editMetadata(root -> root.put("configHash", "0000"));

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "entries of a snapshot that cannot be interpreted should be re-extracted");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void persistedStaleFlagsResumeSelectively() throws Exception
  {
    Path fileA = writeDbFile("a.txt", "alpha alpha alpha"),
         fileB = writeDbFile("b.txt", "gamma gamma gamma");

    activateRegistry(fileA, fileB);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt") && found(indexer, "gamma", "b.txt"), "initial build should index both files");
    closeSession();

    // Fabricate a mid-reindex snapshot: the recorded manifest is current but only a.txt is
    // still stale, as if a reindex was interrupted after b.txt had been re-extracted

    editMetadata(root -> entryFor(root, "a.txt").put("stale", Boolean.TRUE));

    swapContentPreservingIdentity(fileA, "bravo bravo bravo");
    swapContentPreservingIdentity(fileB, "delta delta delta");

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "stale entry should be re-extracted on resume");

    assertTrue (found(indexer, "gamma", "b.txt"), "non-stale entry should keep its existing document");
    assertFalse(found(indexer, "delta", "b.txt"), "non-stale entry should not have been re-extracted");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void staleNoTextFileGetsFreshAttempt() throws Exception
  {
    Path file = writeDbFile("c.txt", "     ");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    assertFalse(indexer.isFileIndexed(FilePath.of(file)), "whitespace-only file should have no extractable text");
    closeSession();

    // Under the old configuration nothing was extractable; a config change means the
    // extractor may now succeed, so the unchanged NO_TEXT skip must not apply

    swapContentPreservingIdentity(file, "delta");

    buildAndAwait(openSession(SCHEMA_V2));
    awaitTrue(() -> found(indexer, "delta", "c.txt"), "stale NO_TEXT file should get a fresh extraction attempt");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void staleFlagsSurviveASessionWithNoIndexingProgress() throws Exception
  {
    Path file = writeDbFile("a.txt", "alpha alpha alpha");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "initial build should index the file");
    closeSession();

    swapContentPreservingIdentity(file, "bravo bravo bravo");

    // A session that sees the new config but never starts indexing (e.g. background
    // indexing disabled, or the app exits first). Its metadata snapshot is written
    // with the CURRENT manifest, so the per-file stale flags it persists are the
    // only thing keeping the pending reindex alive.

    openSession(SCHEMA_V2);
    closeSession();

    buildAndAwait(openSession(SCHEMA_V2));
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "stale flags persisted without progress should still drive the reindex");

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void buildDropsTheEntryOfAFileRemovedBetweenSessions() throws Exception
  {
    Path fileA = writeDbFile("a.txt", "alpha alpha alpha"),
         fileB = writeDbFile("b.txt", "gamma gamma gamma");

    activateRegistry(fileA, fileB);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt") && found(indexer, "gamma", "b.txt"), "initial build should index both files");
    closeSession();

    // b.txt goes away while the application is not running, so the next session's registry,
    // like the folder walk that fills it at launch, holds only a.txt

    Files.delete(fileB);

    FilePathRegistryTestHelper.deactivate();
    activateRegistry(fileA);

    swapContentPreservingIdentity(fileA, "bravo bravo bravo");

    openSession(SCHEMA_V1, ExtractorKind.TIKA, "a newer Tika");

    assertTrue(indexer.getStatistics().contains("Awaiting re-extraction after configuration change: 2"), indexer.getStatistics());

    buildAndAwait(indexer);
    awaitTrue(() -> found(indexer, "bravo", "a.txt"), "the file that is still there should be re-extracted");

    // Only the build has run; the consistency check, which drops such entries too, is minutes
    // away. There is no file to re-extract b.txt's entry from, so the entry must be gone
    // instead of being counted as awaiting re-extraction once the build is complete.

    assertFalse(indexer.getStatistics().contains("Awaiting re-extraction"), indexer.getStatistics());
    assertFalse(found(indexer, "gamma", "b.txt"), "a search no longer finds the file that is gone");

    closeSession();

    assertFalse(readMetadata().getArray("files").objStream().anyMatch(obj -> "b.txt".equals(obj.getStr("path"))),
                "the snapshot no longer holds the entry of the file that is gone");
  }

//---------------------------------------------------------------------------

  /** A parser can throw an Error on some files. Such a file is recorded as failed, as when its
   *  extraction fails in any other way, and the build goes on to complete, so a file that a
   *  configuration change made stale is not left counted as awaiting re-extraction. */
  @Test void extractorThatThrowsFailsOnlyTheFileItThrewOn() throws Exception
  {
    Path fileA = writeDbFile("a.txt", "alpha alpha alpha"),
         fileB = writeDbFile("b.txt", "gamma gamma gamma");

    activateRegistry(fileA, fileB);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt") && found(indexer, "gamma", "b.txt"), "initial build should index both files");
    closeSession();

    openSession(SCHEMA_V1, ExtractorKind.TIKA, "a newer Tika");

    // In place of the newer Tika: a parser that overflows the stack on a.txt and finds new text in b.txt

    indexer.setTikaStandInForTesting(filePath ->
    {
      if ("a.txt".equals(filePath.getNameOnly().toString()))
        throw new StackOverflowError();

      return new ExtractionResult("delta delta delta", null, 0);
    });

    buildAndAwait(indexer);
    awaitTrue(() -> found(indexer, "delta", "b.txt"), "the other file should be re-extracted");

    String stats = indexer.getStatistics();

    assertTrue (stats.contains("Failed: 1\n"), stats);
    assertTrue (stats.contains("\n  a.txt"), stats);
    assertFalse(stats.contains("Awaiting re-extraction"), stats);

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void statisticsMarkEmptyFilesAmongThoseWithoutText() throws Exception
  {
    Path emptyFile = writeDbFile("empty.txt", ""),
         blankFile = writeDbFile("blank.txt", "     ");

    activateRegistry(emptyFile, blankFile);

    buildAndAwait(openSession(SCHEMA_V1));

    String stats = indexer.getStatistics();

    assertTrue(stats.contains("No extractable text: 2 (empty files: 1)"), stats);
    assertTrue(stats.contains("\n  empty.txt (empty file)"), stats);

    // A file that has content but no text is listed without the marker

    assertTrue(stats.contains("\n  blank.txt"), stats);
    assertFalse(stats.contains("blank.txt (empty file)"), stats);

    closeSession();
  }

//---------------------------------------------------------------------------

  @Test void countMatchesCountsOnlyFilesInTheSearchScope() throws Exception
  {
    Path subDir = Files.createDirectory(dbRoot.resolve("sub")),
         inRoot = writeDbFile("a.txt", "alpha"),
         first  = writeDbFile("sub/b.txt", "alpha"),
         second = writeDbFile("sub/c.txt", "alpha"),
         other  = writeDbFile("d.txt", "bravo");

    activateRegistry(subDir, inRoot, first, second, other);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> indexer.countMatches("alpha", null, null, null) == 3, "with no scope, every matching file should be counted");

    assertEquals(2, indexer.countMatches("alpha", null, null, "sub/"), "a folder counts only the files under it");
    assertEquals(2, indexer.countMatches("alpha", "a*, c*", null, null), "a file mask counts only the files whose names it matches");
    assertEquals(1, indexer.countMatches("alpha", "c*", null, "sub/"), "a folder and a file mask both apply");
    assertEquals(2, indexer.countMatches("alpha", null, Set.of("a.txt", "sub/b.txt", "d.txt"), null), "a path scope counts only its matching files");

    closeSession();
  }

//---------------------------------------------------------------------------

  /** A blank query lists the files in its scope from the file registry rather than the index,
   *  so the listing also holds the files a search cannot find, each saying why; temporary files
   *  stay out of it as they stay out of the index. */
  @Test void listingCoversEveryFileInTheScopeAndSaysWhetherASearchCouldFindIt() throws Exception
  {
    Path subDir   = Files.createDirectory(dbRoot.resolve("sub")),
         exclDir  = Files.createDirectory(dbRoot.resolve("excluded")),
         indexed  = writeDbFile("a.txt", "alpha"),
         noText   = writeDbFile("sub/empty.txt", ""),
         image    = writeDbFile("sub/picture.jpg", new byte[] { 1, 2, 3 }),
         excluded = writeDbFile("excluded/b.txt", "alpha"),
         lockFile = writeDbFile("sub/~$lock.txt", "alpha");

    activateRegistry(subDir, exclDir, indexed, noText, image, excluded, lockFile);

    openSession(SCHEMA_V1);
    indexer.setExcludedPaths(List.of(FilePath.of(exclDir)));

    assertEquals(Map.of("a.txt", PENDING, "sub/empty.txt", PENDING, "sub/picture.jpg", UNSUPPORTED_TYPE, "excluded/b.txt", EXCLUDED),
                 searchabilities(indexer.listFiles(null, null)),
                 "before the build, every file but the temporary one is listed, the indexable ones as pending");

    buildAndAwait(indexer);

    assertEquals(Map.of("a.txt", INDEXED, "sub/empty.txt", NO_TEXT, "sub/picture.jpg", UNSUPPORTED_TYPE, "excluded/b.txt", EXCLUDED),
                 searchabilities(indexer.listFiles(null, null)),
                 "after the build, each file says what the index made of it");

    assertEquals(List.of("sub/empty.txt", "sub/picture.jpg"), paths(indexer.listFiles("sub/", null)), "a folder lists only the files under it, sorted by path");
    assertEquals(List.of("a.txt", "excluded/b.txt", "sub/empty.txt"), paths(indexer.listFiles(null, "*.txt")), "a file mask lists only the files whose names it matches");
    assertEquals(List.of("sub/empty.txt"), paths(indexer.listFiles("sub/", "*.txt")), "a folder and a file mask both apply");

    assertEquals(new ListedFile("sub/empty.txt", NO_TEXT), indexer.listFile(FilePath.of(noText)), "one file is reported as the listing reports it");
    assertNull(indexer.listFile(FilePath.of(lockFile)), "a temporary file is not reported");

    Files.delete(image);

    assertEquals(List.of("sub/empty.txt"), paths(indexer.listFiles("sub/", null)), "a file that is gone is not listed, though the registry still holds its path");

    closeSession();
  }

//---------------------------------------------------------------------------

  /** In a debugging session, the folders the in-app test runners create their files in are reserved:
   *  nothing in them is indexed, a listing reports their files as reserved, and entries made for them
   *  in an ordinary session are dropped when the indexer comes online. In an ordinary session they are
   *  indexed like any other folder. */
  @Test void inAppTestRunnerFoldersAreReservedInADebuggingSession() throws Exception
  {
    String fmRelPath       = FILE_MANAGER_TEST_FOLDER_NAME  + "/b.txt",
           deletionRelPath = FILE_DELETION_TEST_FOLDER_NAME + "/c.txt";

    Path fmDir        = Files.createDirectory(dbRoot.resolve(FILE_MANAGER_TEST_FOLDER_NAME )),
         deletionDir  = Files.createDirectory(dbRoot.resolve(FILE_DELETION_TEST_FOLDER_NAME)),
         ordinary     = writeDbFile("a.txt", "alpha"),
         fmFile       = writeDbFile(fmRelPath, "alpha"),
         deletionFile = writeDbFile(deletionRelPath, "alpha");

    activateRegistry(fmDir, deletionDir, ordinary, fmFile, deletionFile);

    openSession(SCHEMA_V1);
    buildAndAwait(indexer);

    assertEquals(Map.of("a.txt", INDEXED, fmRelPath, INDEXED, deletionRelPath, INDEXED), searchabilities(indexer.listFiles(null, null)),
                 "in an ordinary session, the test runners' folders are indexed like any other");

    closeSession();

    openDebuggingSession(SCHEMA_V1);

    assertEquals(1, indexer.getIndexedFileCount(), "coming online in a debugging session drops the entries made for the test runners' files");

    buildAndAwait(indexer);

    assertEquals(1, indexer.getIndexedFileCount(), "the build indexes nothing in the test runners' folders");
    assertEquals(Map.of("a.txt", INDEXED, fmRelPath, RESERVED_FILE, deletionRelPath, RESERVED_FILE), searchabilities(indexer.listFiles(null, null)),
                 "a listing reports the test runners' files as reserved");

    closeSession();
  }

//---------------------------------------------------------------------------

  /** An exclusions file that cannot be read leaves nothing excluded, but is kept: saving settings that
   *  did not change writes nothing, and saving different ones first keeps a copy of the file. */
  @Test void unreadableExclusionsFileIsKept() throws Exception
  {
    Path exclDir        = Files.createDirectory(dbRoot.resolve("excluded")),
         exclusionsFile = indexDir.resolve("exclusions.json");

    String unreadable = "{ \"excludedPaths\": [ \"excluded\"";  // Cut off

    Files.writeString(exclusionsFile, unreadable, StandardCharsets.UTF_8);

    activateRegistry(exclDir);
    openSession(SCHEMA_V1);

    assertNotNull(indexer.exclusionsReadError(), "the failure to read the file is reported");
    assertEquals(List.of(), indexer.getExcludedPaths(), "nothing is excluded until the file can be read");

    indexer.setExcludedFileMasks("");
    indexer.setExcludedPaths(List.of());

    assertEquals(unreadable, Files.readString(exclusionsFile, StandardCharsets.UTF_8), "saving settings that did not change leaves the file as it was");

    indexer.setExcludedPaths(List.of(FilePath.of(exclDir)));

    assertEquals(unreadable, Files.readString(indexDir.resolve("exclusions-unreadable.json"), StandardCharsets.UTF_8), "a copy of the unreadable file is kept");
    assertNull(indexer.exclusionsReadError(), "the file now holds what was saved");

    closeSession();
    openSession(SCHEMA_V1);

    assertNull(indexer.exclusionsReadError(), "the saved file can be read");
    assertEquals(List.of(FilePath.of(exclDir)), indexer.getExcludedPaths(), "the saved exclusions are read back");

    closeSession();
  }

//---------------------------------------------------------------------------

  /** Files reserved for the database are listed as reserved: everything in its XML folder, which is
   *  never indexed even when of an indexable type, such as a description template, and any other
   *  file the database protects, such as its .hdb file. An .hdb file it does not protect is listed
   *  by its type, like any other file. */
  @Test void listingReportsReservedFilesAsReserved() throws Exception
  {
    String recordRelPath   = DEFAULT_XML_PATH + "/Persons.xml",
           templateRelPath = DEFAULT_XML_PATH + '/' + DESC_TEMPLATE_FOLDER_NAME + "/Work.html";

    Path xmlDir      = Files.createDirectory(dbRoot.resolve(DEFAULT_XML_PATH)),
         templateDir = Files.createDirectory(xmlDir.resolve(DESC_TEMPLATE_FOLDER_NAME)),
         recordFile  = writeDbFile(recordRelPath, "<records/>"),
         template    = writeDbFile(templateRelPath, "<html><body>alpha</body></html>"),
         hdbFile     = writeDbFile("database.hdb", recordRelPath),
         otherHdb    = writeDbFile("old copy.hdb", recordRelPath),
         document    = writeDbFile("a.txt", "alpha");

    activateRegistry(xmlDir, templateDir, recordFile, template, hdbFile, otherHdb, document);

    protectedFiles = filePath -> filePath.equals(FilePath.of(hdbFile));  // As the database protects its own .hdb file

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "alpha", "a.txt"), "the document should be indexed");

    assertFalse(found(indexer, "alpha", templateRelPath), "the template is not indexed, though its type is indexable");

    assertEquals(Map.of(recordRelPath, RESERVED_FILE, templateRelPath, RESERVED_FILE, "database.hdb", RESERVED_FILE, "old copy.hdb", UNSUPPORTED_TYPE, "a.txt", INDEXED),
                 searchabilities(indexer.listFiles(null, null)),
                 "the files reserved for the database are listed as reserved, the others by what the index made of them");

    closeSession();
  }

//---------------------------------------------------------------------------

  private static List<String> paths(List<ListedFile> listed)
  {
    return listed.stream().map(ListedFile::path).toList();
  }

//---------------------------------------------------------------------------

  private static Map<String, FileSearchability> searchabilities(List<ListedFile> listed)
  {
    Map<String, FileSearchability> map = new HashMap<>();
    listed.forEach(file -> map.put(file.path(), file.searchability()));
    return map;
  }

//---------------------------------------------------------------------------

  /** The number of highlights in a file's highlighted passages. */
  private static int hitCount(List<SearchResult> highlighted)
  {
    return highlighted.getFirst().pageMatches().stream().mapToInt(pageMatch -> pageMatch.hitRanges().size()).sum();
  }

//---------------------------------------------------------------------------

  /** The Matches column shows the count from the index while the context pane counts the
   *  highlights, so the two must agree, including where a query's matches overlap. */
  @Test void countMatchesPerFileAgreesWithHighlighting() throws Exception
  {
    Path file = writeDbFile("a.txt", "Friedrich Nietzsche wrote this. Later Nietzsche changed his mind. " +
                                     "An egalitarian view; egalitarianism differs. Behind the veil of ignorance, the veil hides much. " +
                                     "See https://example.org/library/utilitarianism-and-rules for more.");
    activateRegistry(file);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "nietzsche", "a.txt"), "initial build should index the file");

    List<SearchResult> light = List.of(new SearchResult("a.txt", 0f, null, null));

    // Search keys: overlapping keys, where "Friedrich Nietzsche" holds a match of the second
    // key too, and a match inside a web address

    for (Map.Entry<String, Integer> entry : Map.of("Friedrich Nietzsche; ^Nietzsche", 2, "utilitaria", 1).entrySet())
    {
      String keys = entry.getKey();
      Query query = FullTextIndexer.buildSearchKeyQuery(keys);

      assertEquals(entry.getValue(), hitCount(indexer.highlightResults(query, SearchKeys.buildAdHocLookup(keys), light, 10_000)), keys);
      assertEquals(entry.getValue(), indexer.countMatchesPerFile(query, List.of("a.txt"), null).get("a.txt"), keys);
    }

    // Plain queries whose clauses match the same word, or a word within a phrase

    for (Map.Entry<String, Integer> entry : Map.of("egalitarian OR egalitarian*", 2, "\"veil of ignorance\" OR veil", 2).entrySet())
    {
      String queryStr = entry.getKey();

      assertEquals(entry.getValue(), hitCount(indexer.highlightResults(queryStr, light, 10_000)), queryStr);
      assertEquals(entry.getValue(), indexer.countMatchesPerFile(queryStr, List.of("a.txt"), null).get("a.txt"), queryStr);
    }

    closeSession();
  }

//---------------------------------------------------------------------------

  /** A OneNote section's text holds one paragraph or string per line and hardly any sentence
   *  ends, so its passages are runs of whole lines around each hit; a text file with the same
   *  lines keeps its sentence passage, which here is the whole file. */
  @Test void oneNotePassagesAreRunsOfWholeLinesAroundTheHit() throws Exception
  {
    StringBuilder lines = new StringBuilder();

    for (int lineNdx = 0; lineNdx < 40; lineNdx++)
      lines.append(lineNdx == 19 ? "zulu" : String.format("echo %02d", lineNdx + 1)).append('\n');

    Path section = writeDbFile("notes.one", oneNoteSectionTheParserRejects(ONENOTE_HEADER_LENGTH, lines.toString(), "")),
         text    = writeDbFile("notes.txt", lines.toString());

    activateRegistry(section, text);

    buildAndAwait(openSession(SCHEMA_V1));
    awaitTrue(() -> found(indexer, "zulu", "notes.one") && found(indexer, "zulu", "notes.txt"), "the build should index both files");

    String content = indexer.getStoredContent("notes.one");

    PageMatch sectionPassage = indexer.highlightResults("zulu", List.of(new SearchResult("notes.one", 0f, null, null)), 10_000).getFirst().pageMatches().getFirst(),
              textPassage    = indexer.highlightResults("zulu", List.of(new SearchResult("notes.txt", 0f, null, null)), 10_000).getFirst().pageMatches().getFirst();

    int start = sectionPassage.startOffset(), end = sectionPassage.endOffset();

    assertTrue((start == 0) || (content.charAt(start - 1) == '\n'), "a OneNote passage begins at the start of a line");
    assertTrue((end == content.length()) || (content.charAt(end - 1) == '\n'), "a OneNote passage ends at the end of a line");
    assertTrue(sectionPassage.snippet().lines().count() > 1, "a OneNote passage holds the lines around the hit too");
    assertFalse(sectionPassage.snippet().contains("echo 01") || sectionPassage.snippet().contains("echo 40"), "a OneNote passage holds only the lines near the hit");

    assertTrue(textPassage.snippet().contains("echo 01") && textPassage.snippet().contains("echo 40"), "a text file's passage is its sentence, here the whole file");

    closeSession();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

/*
 * Copyright 2026 Jason Winning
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

package org.hypernomicon.previewWindow;

import static org.hypernomicon.util.TestUtil.*;

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.*;
import java.util.concurrent.*;

import org.hypernomicon.previewWindow.ConversionSession.ConversionState;
import org.hypernomicon.previewWindow.ConversionSession.NoOfficeInstallationException;
import org.hypernomicon.previewWindow.DocumentArtifactService.ConverterBackend;
import org.hypernomicon.previewWindow.DocumentArtifactService.ConverterState;
import org.hypernomicon.util.file.FilePath;

import org.jodconverter.core.office.OfficeException;

import org.junit.jupiter.api.*;
import org.junit.jupiter.api.io.TempDir;

//---------------------------------------------------------------------------

/**
 * Contract tests for {@link DocumentArtifactService}, run against a fake
 * {@link ConverterBackend} (no LibreOffice involved). These are the executable
 * boundary contracts for the conversion service: keyed join, FIFO without
 * displacement, retry/salvage policy, cache retention/eviction/leasing, and
 * shutdown semantics. Extraction futures (which complete off the FX thread)
 * are used for synchronization throughout, so no JavaFX bootstrap is needed.
 */
class DocumentArtifactServiceTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String DOCX_MIME = "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
                              FAKE_OFFICE_PATH = "C:\\fake\\office";

  private static final byte[] COMPLETE_PDF_BYTES = "%PDF-1.4 fake artifact content padding padding %%EOF".getBytes(StandardCharsets.US_ASCII);

  private static final long EVICTION_TIMEOUT_MS = 5_000;

  @TempDir Path tempDirPath;

  private FakeBackend backend;

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Fake converter: successful conversions write a structurally complete PDF
   * to the target; failure behavior is scripted per test via the fields.
   */
  private static final class FakeBackend implements ConverterBackend
  {
    private final List<String> convertedSources = Collections.synchronizedList(new ArrayList<>());

    private volatile boolean running = false, failEnsureRunning = false, writeCompletePdfBeforeThrow = false;
    private volatile int conversionsToFail = 0;

    private volatile CountDownLatch convertStarted = null, convertMayProceed = null,
                                    ensureRunningStarted = null, ensureRunningMayProceed = null;

    @Override public boolean needsStart(String officePath) { return running == false; }

    @Override public boolean ensureRunning(String officePath)
    {
      if (ensureRunningStarted != null)
        ensureRunningStarted.countDown();

      if (ensureRunningMayProceed != null)
      {
        try { ensureRunningMayProceed.await(10, TimeUnit.SECONDS); }
        catch (InterruptedException e) { Thread.currentThread().interrupt(); }
      }

      if (failEnsureRunning) return false;

      running = true;
      return true;
    }

    @Override public void convert(FilePath source, FilePath target) throws OfficeException
    {
      convertedSources.add(source.getNameOnly().toString());

      if (convertStarted != null)
        convertStarted.countDown();

      if (convertMayProceed != null)
      {
        try { convertMayProceed.await(10, TimeUnit.SECONDS); }
        catch (InterruptedException e) { Thread.currentThread().interrupt(); }
      }

      if (conversionsToFail > 0)
      {
        conversionsToFail--;

        if (writeCompletePdfBeforeThrow)
          writeTarget(target);

        throw new OfficeException("fake conversion failure");
      }

      writeTarget(target);
    }

    /** A write failure is reported as OfficeException, like the real backend
     *  would if the target directory vanished. During shutdown this is a
     *  legitimate race: the cleanup thread deletes the artifact root while an
     *  unblocked in-flight conversion is still writing. */
    private static void writeTarget(FilePath target) throws OfficeException
    {
      try { Files.write(target.toPath(), COMPLETE_PDF_BYTES); }
      catch (IOException e) { throw new OfficeException("fake backend could not write target", e); }
    }

    @Override public void stop() { running = false; }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @BeforeEach void setUp()
  {
    DocumentArtifactService.resetForTesting();

    backend = new FakeBackend();
    DocumentArtifactService.setBackendFactoryForTesting(() -> backend);
    DocumentArtifactService.setOfficeHomeSupplierForTesting(() -> FAKE_OFFICE_PATH);
  }

  @AfterEach void tearDown()
  {
    DocumentArtifactService.shutdown();
    DocumentArtifactService.resetForTesting();
  }

//---------------------------------------------------------------------------

  private FilePath newSourceDoc(String name) throws IOException
  {
    Path filePath = tempDirPath.resolve(name);
    Files.writeString(filePath, "source content of " + name);
    return FilePath.of(filePath);
  }

  private static ConversionSession sessionFor(FilePath filePath)
  {
    return DocumentArtifactService.getOrCreateSessionForTesting(filePath, DOCX_MIME);
  }

  private static FilePath convertAndAwait(ConversionSession session) throws Exception
  {
    CompletableFuture<FilePath> future = session.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(session);
    return future.get(10, TimeUnit.SECONDS);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Test void sameContentSharesOneSession() throws Exception
  {
    FilePath source = newSourceDoc("a.docx");

    assertSame(sessionFor(source), sessionFor(source));
  }

//---------------------------------------------------------------------------

  @Test void modifiedContentGetsFreshSession() throws Exception
  {
    FilePath source = newSourceDoc("a.docx");

    ConversionSession before = sessionFor(source);

    Files.writeString(source.toPath(), "modified content that is longer than before");

    assertNotSame(before, sessionFor(source));
  }

//---------------------------------------------------------------------------

  @Test void conversionCompletesSessionWithArtifact() throws Exception
  {
    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    FilePath artifact = convertAndAwait(session);

    assertEquals(ConversionState.COMPLETED, session.state());
    assertTrue(artifact.exists());
    assertTrue(artifact.toString().contains("hnTempOfficePreview-"));
    assertEquals(List.of("a.docx"), backend.convertedSources);
  }

//---------------------------------------------------------------------------

  @Test void conversionsRunInFifoOrderAndNothingIsDisplaced() throws Exception
  {
    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);

    ConversionSession first  = sessionFor(newSourceDoc("first.docx")),
                      second = sessionFor(newSourceDoc("second.docx")),
                      third  = sessionFor(newSourceDoc("third.docx"));

    CompletableFuture<FilePath> firstFuture  = first .subscribeExtraction(),
                                secondFuture = second.subscribeExtraction(),
                                thirdFuture  = third .subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(first);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // first conversion under way

    DocumentArtifactService.enqueueForTesting(second);

    // The second starts on the other office process; the third waits for one to be free

    awaitTrue(() -> backend.convertedSources.size() == 2, "the second conversion should have started");

    DocumentArtifactService.enqueueForTesting(third);

    backend.convertMayProceed.countDown();

    firstFuture .get(10, TimeUnit.SECONDS);
    secondFuture.get(10, TimeUnit.SECONDS);
    thirdFuture .get(10, TimeUnit.SECONDS);

    assertEquals(List.of("first.docx", "second.docx", "third.docx"), backend.convertedSources);
  }

//---------------------------------------------------------------------------

  @Test void secondDocumentConvertsWhileFirstIsUnderWayAndThirdWaits() throws Exception
  {
    backend.convertStarted = new CountDownLatch(2);
    backend.convertMayProceed = new CountDownLatch(1);

    ConversionSession first  = sessionFor(newSourceDoc("first.docx")),
                      second = sessionFor(newSourceDoc("second.docx")),
                      third  = sessionFor(newSourceDoc("third.docx"));

    CompletableFuture<FilePath> firstFuture  = first .subscribeExtraction(),
                                secondFuture = second.subscribeExtraction(),
                                thirdFuture  = third .subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(first);
    DocumentArtifactService.enqueueForTesting(second);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS), "both documents should be converting at once, one per office process");

    DocumentArtifactService.enqueueForTesting(third);

    assertEquals(ConversionState.CONVERTING, first .state());
    assertEquals(ConversionState.CONVERTING, second.state());
    assertEquals(ConversionState.PENDING   , third .state(), "a third document should wait for an office process to be free");
    assertEquals(2, backend.convertedSources.size());

    backend.convertMayProceed.countDown();

    firstFuture .get(10, TimeUnit.SECONDS);
    secondFuture.get(10, TimeUnit.SECONDS);
    thirdFuture .get(10, TimeUnit.SECONDS);

    assertEquals("third.docx", backend.convertedSources.getLast());
  }

//---------------------------------------------------------------------------

  @Test void reEnqueueJoinsInFlightConversion() throws Exception
  {
    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    CompletableFuture<FilePath> future = session.subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(session);
    DocumentArtifactService.enqueueForTesting(session);
    DocumentArtifactService.enqueueForTesting(session);

    future.get(10, TimeUnit.SECONDS);

    assertEquals(1, backend.convertedSources.size());
  }

//---------------------------------------------------------------------------

  @Test void abandonedQueuedSessionIsCancelledAndNeverConverted() throws Exception
  {
    backend.convertStarted = new CountDownLatch(2);
    backend.convertMayProceed = new CountDownLatch(1);

    FilePath queuedSource = newSourceDoc("queued.docx");

    ConversionSession first  = sessionFor(newSourceDoc("first.docx")),
                      second = sessionFor(newSourceDoc("second.docx")),
                      queued = sessionFor(queuedSource),
                      last   = sessionFor(newSourceDoc("last.docx"));

    CompletableFuture<FilePath> firstFuture  = first .subscribeExtraction(),
                                secondFuture = second.subscribeExtraction(),
                                queuedFuture = queued.subscribeExtraction(),
                                lastFuture   = last  .subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(first);
    DocumentArtifactService.enqueueForTesting(second);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // both office processes busy

    DocumentArtifactService.enqueueForTesting(queued);
    DocumentArtifactService.enqueueForTesting(last);

    queuedFuture.cancel(true);  // its only subscriber leaves while it waits in the queue

    assertEquals(ConversionState.CANCELLED, queued.state());
    assertTrue(queued.isRetired(), "an abandoned session must refuse new subscribers");
    assertNotSame(queued, sessionFor(queuedSource), "an abandoned session must not be handed out again");

    backend.convertMayProceed.countDown();

    firstFuture .get(10, TimeUnit.SECONDS);
    secondFuture.get(10, TimeUnit.SECONDS);
    lastFuture  .get(10, TimeUnit.SECONDS);

    assertEquals(3, backend.convertedSources.size());
    assertFalse(backend.convertedSources.contains("queued.docx"));
  }

//---------------------------------------------------------------------------

  @Test void conversionLeftUnderWayFinishesIntoTheCache() throws Exception
  {
    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);

    FilePath source = newSourceDoc("a.docx");
    ConversionSession session = sessionFor(source);
    CompletableFuture<FilePath> future = session.subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(session);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // conversion under way

    future.cancel(true);  // its only subscriber leaves

    assertEquals(ConversionState.CONVERTING, session.state());
    assertFalse(session.isRetired());
    assertSame(session, sessionFor(source), "a conversion under way must stay registered");

    backend.convertMayProceed.countDown();

    awaitTrue(() -> session.state() == ConversionState.COMPLETED, "the conversion should have run to the end");

    CompletableFuture<FilePath> later = session.subscribeExtraction();

    assertTrue(later.isDone(), "the result should be served from the cache");
    assertTrue(later.get().exists());
    assertSame(session, sessionFor(source));
  }

//---------------------------------------------------------------------------

  @Test void consumerComingBackRejoinsConversionUnderWay() throws Exception
  {
    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);

    FilePath source = newSourceDoc("a.docx");
    ConversionSession session = sessionFor(source);
    CompletableFuture<FilePath> leaving = session.subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(session);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // conversion under way

    leaving.cancel(true);

    CompletableFuture<FilePath> returning = DocumentArtifactService.subscribeAndEnqueue(source, DOCX_MIME, ConversionSession::subscribeExtraction);

    backend.convertMayProceed.countDown();

    FilePath artifact = returning.get(10, TimeUnit.SECONDS);

    assertEquals(session.convertedPath(), artifact, "the returning consumer should get the result of the conversion it rejoined");
    assertEquals(List.of("a.docx"), backend.convertedSources, "the document should not be converted a second time");
  }

//---------------------------------------------------------------------------

  @Test void failedConversionLeftUnderWayIsDropped() throws Exception
  {
    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);
    backend.conversionsToFail = 2;  // the first attempt and the retry

    FilePath source = newSourceDoc("a.docx");
    ConversionSession session = sessionFor(source);
    CompletableFuture<FilePath> future = session.subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(session);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // conversion under way

    future.cancel(true);

    backend.convertMayProceed.countDown();

    awaitTrue(session::isRetired, "a failed conversion nobody is waiting for should be dropped");

    assertEquals(ConversionState.FAILED, session.state());
    assertNotSame(session, sessionFor(source));
  }

//---------------------------------------------------------------------------

  @Test void subscriptionRefusedByRetiredSessionGoesToFreshSession() throws Exception
  {
    FilePath source = newSourceDoc("a.docx");
    List<ConversionSession> offered = new ArrayList<>();

    CompletableFuture<FilePath> future = DocumentArtifactService.subscribeAndEnqueue(source, DOCX_MIME, session ->
    {
      offered.add(session);

      assertTrue(offered.size() <= 2, "the lookup kept handing out a retired session");

      // The first session found is retired just before the subscription, as when
      // another thread drops it at that moment, and is still registered.

      if (offered.size() == 1)
        assertTrue(session.retireIfUnsubscribedAndNotCompleted());

      return session.subscribeExtraction();
    });

    future.get(10, TimeUnit.SECONDS);

    assertEquals(2, offered.size());
    assertNotSame(offered.get(0), offered.get(1));
    assertSame(offered.get(1), sessionFor(source), "the session subscribed to should be the registered one");
    assertEquals(1, backend.convertedSources.size());
  }

//---------------------------------------------------------------------------

  @Test void noOfficeConfiguredFailsWithSpecificException() throws Exception
  {
    DocumentArtifactService.setOfficeHomeSupplierForTesting(() -> "");

    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    CompletableFuture<FilePath> future = session.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(session);

    ExecutionException thrown = assertThrows(ExecutionException.class, () -> future.get(10, TimeUnit.SECONDS));

    assertInstanceOf(NoOfficeInstallationException.class, thrown.getCause());
    assertEquals(ConversionState.FAILED, session.state());
  }

//---------------------------------------------------------------------------

  @Test void converterStartupFailureFailsSession() throws Exception
  {
    backend.failEnsureRunning = true;

    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    CompletableFuture<FilePath> future = session.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(session);

    ExecutionException thrown = assertThrows(ExecutionException.class, () -> future.get(10, TimeUnit.SECONDS));

    assertInstanceOf(IOException.class, thrown.getCause());
    assertEquals(ConverterState.STOPPED, DocumentArtifactService.converterState());
  }

//---------------------------------------------------------------------------

  @Test void failedConversionIsRetriedOnce() throws Exception
  {
    backend.conversionsToFail = 1;

    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    convertAndAwait(session);

    assertEquals(ConversionState.COMPLETED, session.state());
    assertEquals(2, backend.convertedSources.size());
  }

//---------------------------------------------------------------------------

  @Test void completePdfIsSalvagedWithoutRetry() throws Exception
  {
    backend.conversionsToFail = 1;
    backend.writeCompletePdfBeforeThrow = true;

    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    FilePath artifact = convertAndAwait(session);

    assertEquals(ConversionState.COMPLETED, session.state());
    assertTrue(artifact.exists());
    assertEquals(1, backend.convertedSources.size());  // salvage means no second attempt
  }

//---------------------------------------------------------------------------

  @Test void doubleFailureFailsSession() throws Exception
  {
    backend.conversionsToFail = 2;

    ConversionSession session = sessionFor(newSourceDoc("a.docx"));

    CompletableFuture<FilePath> future = session.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(session);

    ExecutionException thrown = assertThrows(ExecutionException.class, () -> future.get(10, TimeUnit.SECONDS));

    assertInstanceOf(OfficeException.class, thrown.getCause());
    assertEquals(2, backend.convertedSources.size());
  }

//---------------------------------------------------------------------------

  @Test void converterStateStaysStartingThroughFirstConversion() throws Exception
  {
    assertEquals(ConverterState.STOPPED, DocumentArtifactService.converterState());

    backend.ensureRunningStarted = new CountDownLatch(1);
    backend.ensureRunningMayProceed = new CountDownLatch(1);
    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);

    ConversionSession first = sessionFor(newSourceDoc("first.docx"));
    CompletableFuture<FilePath> firstFuture = first.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(first);

    // While the office manager is starting up, the state is STARTING (the
    // "starting office document previewer" progress-message window).

    assertTrue(backend.ensureRunningStarted.await(10, TimeUnit.SECONDS));

    assertEquals(ConverterState.STARTING, DocumentArtifactService.converterState());

    backend.ensureRunningMayProceed.countDown();

    // The manager being up does not end the window: the office process is
    // still initializing, and the first conversion absorbs the rest of that
    // time, so the session is converting while the state stays STARTING.

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));

    assertEquals(ConversionState.CONVERTING, first.state());
    assertEquals(ConverterState.STARTING, DocumentArtifactService.converterState());

    backend.convertMayProceed.countDown();

    firstFuture.get(10, TimeUnit.SECONDS);

    assertEquals(ConverterState.RUNNING, DocumentArtifactService.converterState());

    // Later conversions run against the warmed-up process

    backend.convertStarted = new CountDownLatch(1);
    backend.convertMayProceed = new CountDownLatch(1);

    ConversionSession second = sessionFor(newSourceDoc("second.docx"));
    CompletableFuture<FilePath> secondFuture = second.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(second);

    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));

    assertEquals(ConverterState.RUNNING, DocumentArtifactService.converterState());

    backend.convertMayProceed.countDown();

    secondFuture.get(10, TimeUnit.SECONDS);
  }

//---------------------------------------------------------------------------

  @Test void completedSessionIsCachedAfterAbandonment() throws Exception
  {
    FilePath source = newSourceDoc("a.docx");
    ConversionSession session = sessionFor(source);

    convertAndAwait(session);  // future completion also unsubscribes the last subscriber

    assertSame(session, sessionFor(source), "completed session should be served from the cache");
    assertTrue(session.convertedPath().exists());
  }

//---------------------------------------------------------------------------

  @Test void vanishedArtifactEvictsCachedSession() throws Exception
  {
    FilePath source = newSourceDoc("a.docx");
    ConversionSession session = sessionFor(source);

    FilePath artifact = convertAndAwait(session);

    Files.delete(artifact.toPath());  // external temp cleaner

    assertNotSame(session, sessionFor(source), "session with a dangling artifact must be replaced");
    assertTrue(session.isRetired(), "session with a dangling artifact must refuse new subscribers");
  }

//---------------------------------------------------------------------------

  @Test void lruEvictionDeletesOldestUnleasedArtifact() throws Exception
  {
    DocumentArtifactService.setCacheCapForTesting(2);

    ConversionSession first  = sessionFor(newSourceDoc("first.docx")),
                      second = sessionFor(newSourceDoc("second.docx"));

    FilePath firstArtifact  = convertAndAwait(first),
             secondArtifact = convertAndAwait(second);

    ConversionSession third = sessionFor(newSourceDoc("third.docx"));
    FilePath thirdArtifact = convertAndAwait(third);

    // Cache eviction runs in the worker's post-conversion bookkeeping, after the extraction future
    // that convertAndAwait waits on has already completed, so there is nothing to block on.

    awaitTrue(() -> firstArtifact.exists() == false, EVICTION_TIMEOUT_MS, "oldest artifact should have been evicted and deleted");
    assertTrue(first.isRetired(), "an evicted session must refuse new subscribers");
    assertTrue(secondArtifact.exists());
    assertTrue(thirdArtifact.exists());
  }

//---------------------------------------------------------------------------

  @Test void leaseProtectsArtifactFromEviction() throws Exception
  {
    DocumentArtifactService.setCacheCapForTesting(1);

    ConversionSession first = sessionFor(newSourceDoc("first.docx"));
    FilePath firstArtifact = convertAndAwait(first);

    first.lease();

    ConversionSession second = sessionFor(newSourceDoc("second.docx"));
    convertAndAwait(second);

    ConversionSession third = sessionFor(newSourceDoc("third.docx"));
    convertAndAwait(third);

    assertTrue(firstArtifact.exists(), "leased artifact must survive eviction pressure");

    first.release();

    // The next completion triggers another trim; now the released artifact can go.

    convertAndAwait(sessionFor(newSourceDoc("fourth.docx")));

    awaitTrue(() -> firstArtifact.exists() == false, EVICTION_TIMEOUT_MS, "released artifact should be evictable again");
  }

//---------------------------------------------------------------------------

  @Test void shutdownCancelsOutstandingSessions() throws Exception
  {
    backend.convertStarted    = new CountDownLatch(2);
    backend.convertMayProceed = new CountDownLatch(1);

    ConversionSession converting1 = sessionFor(newSourceDoc("converting1.docx")),
                      converting2 = sessionFor(newSourceDoc("converting2.docx")),
                      queued      = sessionFor(newSourceDoc("queued.docx"));

    CompletableFuture<FilePath> converting1Future = converting1.subscribeExtraction(),
                                converting2Future = converting2.subscribeExtraction(),
                                queuedFuture      = queued     .subscribeExtraction();

    DocumentArtifactService.enqueueForTesting(converting1);
    DocumentArtifactService.enqueueForTesting(converting2);
    assertTrue(backend.convertStarted.await(10, TimeUnit.SECONDS));  // both office processes busy
    DocumentArtifactService.enqueueForTesting(queued);

    DocumentArtifactService.shutdown();
    backend.convertMayProceed.countDown();

    // CompletableFuture surfaces CancellationException unwrapped from get()

    assertThrows(CancellationException.class, () -> converting1Future.get(10, TimeUnit.SECONDS));
    assertThrows(CancellationException.class, () -> converting2Future.get(10, TimeUnit.SECONDS));
    assertThrows(CancellationException.class, () -> queuedFuture     .get(10, TimeUnit.SECONDS));
  }

//---------------------------------------------------------------------------

  @Test void enqueueAfterShutdownCancelsImmediately() throws Exception
  {
    DocumentArtifactService.shutdown();

    ConversionSession session = new ConversionSession(newSourceDoc("late.docx"), DOCX_MIME, null);

    CompletableFuture<FilePath> future = session.subscribeExtraction();
    DocumentArtifactService.enqueueForTesting(session);

    // CompletableFuture surfaces CancellationException unwrapped from get()

    assertThrows(CancellationException.class, () -> future.get(10, TimeUnit.SECONDS));
  }

//---------------------------------------------------------------------------

  @Test void officeFinishedWritingPDFChecksHeaderAndTrailer() throws Exception
  {
    Path valid = tempDirPath.resolve("valid.pdf");
    Files.write(valid, COMPLETE_PDF_BYTES);
    assertTrue(DocumentArtifactService.officeFinishedWritingPDF(FilePath.of(valid)));

    Path noTrailer = tempDirPath.resolve("noTrailer.pdf");
    Files.writeString(noTrailer, "%PDF-1.4 content without the trailer marker padding", StandardCharsets.US_ASCII);
    assertFalse(DocumentArtifactService.officeFinishedWritingPDF(FilePath.of(noTrailer)));

    Path noHeader = tempDirPath.resolve("noHeader.pdf");
    Files.writeString(noHeader, "not a pdf at all but long enough to pass length %%EOF", StandardCharsets.US_ASCII);
    assertFalse(DocumentArtifactService.officeFinishedWritingPDF(FilePath.of(noHeader)));

    Path tooShort = tempDirPath.resolve("short.pdf");
    Files.writeString(tooShort, "%PDF-%%EOF", StandardCharsets.US_ASCII);
    assertFalse(DocumentArtifactService.officeFinishedWritingPDF(FilePath.of(tooShort)));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

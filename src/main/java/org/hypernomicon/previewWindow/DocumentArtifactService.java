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

package org.hypernomicon.previewWindow;

import static org.hypernomicon.util.DesktopUtil.*;
import static org.hypernomicon.util.TestContext.*;
import static org.hypernomicon.util.Util.*;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.*;
import java.util.concurrent.CancellationException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Function;
import java.util.function.Supplier;

import org.hypernomicon.HyperTask.HyperThread;
import org.hypernomicon.InterProcClient;
import org.hypernomicon.previewWindow.ConversionSession.ConversionState;
import org.hypernomicon.previewWindow.ConversionSession.NoOfficeInstallationException;
import org.hypernomicon.util.DesktopUtil;
import org.hypernomicon.util.file.FilePath;
import org.hypernomicon.util.file.deletion.FileDeletion;

import org.jodconverter.core.office.OfficeException;
import org.jodconverter.core.office.OfficeUtils;
import org.jodconverter.local.LocalConverter;
import org.jodconverter.local.office.LocalOfficeManager;

//---------------------------------------------------------------------------

/**
 * UI-agnostic service that converts office documents to preview artifacts
 * (PDF, or HTML for spreadsheets) and caches the results by content identity.
 * This class owns what used to be {@code OfficePreviewer}'s conversion
 * internals, with three deliberate differences from the code it replaced:
 * <ul>
 *   <li><b>No UI calls anywhere.</b> Consumers observe progress through their
 *       {@link ConversionSession} subscriptions; the starting-vs-generating
 *       display distinction derives from {@link #converterState()}. (The old
 *       code drove wrapper alt-displays from inside the conversion path, while
 *       holding its queue lock.)</li>
 *   <li><b>Content-keyed sessions.</b> A conversion is identified by
 *       (source path, size, mtime, output format) rather than by
 *       (file, wrapper), so every pane and dialog requesting the same document
 *       shares one conversion and one cached artifact.</li>
 *   <li><b>A real FIFO queue.</b> Requests are queued and all complete; nothing
 *       is displaced or cancelled by a newer request. (The old single-slot
 *       queue cancelled the pending request on every enqueue and compensated
 *       with a cross-tab needs-refresh signal.)</li>
 * </ul>
 * Completed sessions remain registered as an artifact cache, bounded by
 * {@link #CACHE_CAP}: least-recently-used unleased artifacts are evicted (and
 * their files deleted) when the cap is exceeded. A conversion whose consumers
 * all leave while it is under way runs to the end, and its result joins the
 * cache like any other; one still waiting in the queue is dropped. A consumer
 * that is displaying an artifact holds a lease on its session
 * ({@link ConversionSession#lease()}) so the file cannot be deleted out from
 * under the viewer.
 * <p>
 * A session leaves the registry only after it has been retired (see
 * {@link ConversionSession}), and a retired session refuses subscribers.
 * Consumers therefore subscribe through {@link #subscribeAndEnqueue}, which
 * looks the document up again when the session it found was retired before
 * the subscription could be made.
 * <p>
 * Threading: {@link #queueLock} guards only the queue and registry. There is
 * one conversion thread per office process ({@link #OFFICE_PROCESS_COUNT}), so
 * a document can start converting while another is still under way; the
 * threads take sessions from the queue in order and share one backend, whose
 * startup never blocks enqueuers. Session transitions are fired outside all
 * service locks.
 */
final class DocumentArtifactService
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Seam between the conversion threads and the office processes, so contract
   * tests can substitute a fake converter for JodConverter/LibreOffice.
   * All methods except {@link #stop()} are called on the conversion threads,
   * which share one backend: two calls can run at once, and two calls to
   * {@link #ensureRunning} must start the office processes only once.
   */
  interface ConverterBackend
  {
    /** Whether {@link #ensureRunning} would need to (re)start the office
     *  process for the given office path (drives the STARTING state). */
    boolean needsStart(String officePath);

    /** Ensure a converter for the given office path is running, (re)starting
     *  it if needed.
     *  @return true if able to do conversions; false otherwise */
    boolean ensureRunning(String officePath);

    /** Convert the source document into the target file, whose extension
     *  determines the output format. */
    void convert(FilePath source, FilePath target) throws OfficeException;

    /** Stop the office processes. Callable from any thread, including while
     *  {@link #ensureRunning} is starting them. */
    void stop();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Content identity of a conversion: same key = same artifact, shareable
   *  across all consumers. Size/mtime are captured at request time so an
   *  edited file gets a fresh conversion. */
  record ArtifactKey(FilePath sourceFile, long size, Instant modified, boolean convertToHtml) { }

  /** Converter-process lifecycle, observable so display adapters can choose
   *  between "starting converter" and "generating preview" messaging.
   *  STARTING lasts through the first conversion after a (re)start, not just
   *  the process launch; see {@link ConversionWorker#convert}. */
  enum ConverterState { STOPPED, STARTING, RUNNING }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private DocumentArtifactService() { throw new UnsupportedOperationException("Instantiation is not allowed."); }

//---------------------------------------------------------------------------

  /** Maximum number of terminal, unleased artifacts retained in the cache. */
  private static final int CACHE_CAP = 20;

  /** Office processes kept running once the first conversion starts them, and
   *  conversion threads, one per process. With two, a document can start
   *  converting at once while another one, which may have been left, is still
   *  under way. */
  private static final int OFFICE_PROCESS_COUNT = 2;

  private static final Object queueLock = new Object();

  /** FIFO of sessions awaiting conversion. A session appears at most once. */
  private static final ArrayDeque<ConversionSession> queue = new ArrayDeque<>();

  /** All live sessions by content key: queued, converting, and terminal-cached. */
  private static final Map<ArtifactKey, ConversionSession> sessions = new ConcurrentHashMap<>();

  /** Completed sessions in least-recently-used order (most recent last), for cache eviction. */
  private static final LinkedHashSet<ConversionSession> completedLru = new LinkedHashSet<>();

  /** The conversion threads, started together by the first enqueue, and the
   *  backend they share; guarded by {@link #queueLock}. */
  private static final List<ConversionWorker> workers = new ArrayList<>();
  private static ConverterBackend backend = null;

  /** Production backend factory; tests substitute a fake via {@link #setBackendFactoryForTesting}. */
  private static Supplier<ConverterBackend> backendFactory = JodConverterBackend::new;

  /** Production office-home source; tests substitute via {@link #setOfficeHomeSupplierForTesting}. */
  private static Supplier<String> officeHomeSupplier = DesktopUtil::getOfficeHome;

  /** Read under {@code queueLock} by eviction; written only by the test seams, on
   *  the test thread outside the lock, hence volatile. */
  private static volatile int cacheCap = CACHE_CAP;

  private static volatile ConverterState converterState = ConverterState.STOPPED;

  private static volatile boolean shutDown = false;

//---------------------------------------------------------------------------

  static ConverterState converterState()                                      { return converterState; }
  static void setBackendFactoryForTesting(Supplier<ConverterBackend> factory) { assertThatThisIsUnitTestThread(); backendFactory = factory; }
  static void setOfficeHomeSupplierForTesting(Supplier<String> supplier)      { assertThatThisIsUnitTestThread(); officeHomeSupplier = supplier; }
  static void setCacheCapForTesting(int cap)                                  { assertThatThisIsUnitTestThread(); cacheCap = cap; }

  static ConversionSession getOrCreateSessionForTesting(FilePath filePath, String mimetypeStr) { assertThatThisIsUnitTestThread(); return getOrCreateSession(filePath, mimetypeStr); }
  static void enqueueForTesting(ConversionSession session)                                     { assertThatThisIsUnitTestThread(); enqueue(session); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Test-only: joins any prior conversion threads and resets all service state
   * so each test starts fresh. Call after {@link #shutdown()}.
   */
  static void resetForTesting()
  {
    assertThatThisIsUnitTestThread();

    List<ConversionWorker> priorWorkers;

    synchronized (queueLock)
    {
      priorWorkers = new ArrayList<>(workers);
      shutDown = true;
      queueLock.notifyAll();
    }

    for (ConversionWorker priorWorker : priorWorkers)
    {
      try { priorWorker.join(5000); }
      catch (InterruptedException e) { Thread.currentThread().interrupt(); }
    }

    Thread priorCleanup = cleanupThread;

    if (priorCleanup != null)
    {
      try { priorCleanup.join(5000); }
      catch (InterruptedException e) { Thread.currentThread().interrupt(); }

      cleanupThread = null;
    }

    synchronized (queueLock)
    {
      shutDown = false;
      workers.clear();
      backend = null;
      convertingSessions.clear();
      queue.clear();
      completedLru.clear();
    }

    sessions.clear();
    converterState = ConverterState.STOPPED;
    cacheCap = CACHE_CAP;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Subscribes to the session for the given document through the given
   * function, then queues the session for conversion. If the session the
   * lookup found is retired before the function can subscribe to it, the
   * subscription is refused (the function returns {@code null}) and the
   * document is looked up again, which finds a fresh session.
   *
   * @param subscriber subscribes to the session it is given and returns the
   *                   subscription; returns {@code null} only when the session
   *                   refused it
   * @return what the subscriber returned for the session it subscribed to
   */
  static <S> S subscribeAndEnqueue(FilePath filePath, String mimetypeStr, Function<ConversionSession, S> subscriber)
  {
    while (true)
    {
      ConversionSession session = getOrCreateSession(filePath, mimetypeStr);
      S subscription = subscriber.apply(session);

      if (subscription != null)
      {
        enqueue(session);
        return subscription;
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Find or create the session for the given document. The key is the file's
   * content identity, so all consumers of the same (unmodified) document share
   * one session. A cached COMPLETED session whose artifact file has vanished
   * (external temp cleaner) is evicted and replaced with a fresh session.
   * Never returns a session that is already retired.
   */
  private static ConversionSession getOrCreateSession(FilePath filePath, String mimetypeStr)
  {
    ArtifactKey key = keyFor(filePath, mimetypeStr);

    ConversionSession existing = sessions.get(key);

    if ((existing != null) && (existing.state() == ConversionState.COMPLETED) && (existing.convertedPath().exists() == false))
    {
      existing.retire();
      removeSession(key, existing);
    }

    // A session stays registered for a moment after it is retired, until whoever
    // retired it removes it; it is replaced rather than handed out. Its later
    // removal is conditional on the registered session, so it leaves the
    // replacement in place.

    return sessions.compute(key, (_key, registered) ->
    {
      if ((registered != null) && (registered.isRetired() == false))
        return registered;

      ConversionSession session = new ConversionSession(filePath, mimetypeStr, _session -> sessionAbandoned(_key, _session));
      session.setArtifactKey(_key);
      return session;
    });
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static ArtifactKey keyFor(FilePath filePath, String mimetypeStr)
  {
    long size = 0L;
    Instant modified = Instant.EPOCH;

    // A missing/unreadable file gets a degenerate key; the conversion then
    // fails naturally and the failed session is purged on abandonment.

    try
    {
      size     = filePath.size();
      modified = filePath.lastModified();
    }
    catch (IOException e) { noOp(); }

    return new ArtifactKey(filePath, size, modified, ConversionSession.determineConvertToHtml(mimetypeStr));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Called via each session's {@code onAbandoned} hook when its last subscriber
   * leaves. A conversion under way runs on, so that its result joins the cache
   * and a consumer coming back to the document rejoins it; the worker settles
   * the session when the conversion ends. A COMPLETED session stays registered
   * as a cache entry (evicted LRU). Anything else is retired, purged and
   * cancelled, unless a subscriber has arrived since the last one left: then
   * the session is no longer abandoned and is left alone.
   */
  private static void sessionAbandoned(ArtifactKey key, ConversionSession session)
  {
    boolean retired;

    synchronized (queueLock)
    {
      if (convertingSessions.contains(session))
        return;

      // Taken off the queue in the same step as it is retired, so the worker
      // cannot start converting it after all.

      retired = session.retireIfUnsubscribedAndNotCompleted();

      if (retired)
        queue.remove(session);
    }

    if (retired)
    {
      sessions.remove(key, session);

      session.cancel(new CancellationException("All subscribers unsubscribed"));  // no subscriber is left to notify
      return;
    }

    if (session.state() == ConversionState.COMPLETED)
      trimCache();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void removeSession(ArtifactKey key, ConversionSession session)
  {
    sessions.remove(key, session);

    synchronized (queueLock)
    {
      queue.remove(session);
      completedLru.remove(session);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Evicts least-recently-completed, unleased, subscriber-less artifacts beyond
   * the cache cap, deleting their artifact directories. Each is retired as it is
   * chosen, so a consumer that looks it up at the same moment either subscribes
   * first, which keeps it, or is refused and gets a fresh session.
   */
  private static void trimCache()
  {
    List<ConversionSession> evicted = new ArrayList<>();

    synchronized (queueLock)
    {
      Iterator<ConversionSession> it = completedLru.iterator();

      while (((completedLru.size() - evicted.size()) > cacheCap) && it.hasNext())
      {
        ConversionSession candidate = it.next();

        if (candidate.retireIfEvictable())
          evicted.add(candidate);
      }

      evicted.forEach(completedLru::remove);
    }

    for (ConversionSession session : evicted)
    {
      sessions.remove(session.artifactKey(), session);
      deleteArtifactDir(session);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static void deleteArtifactDir(ConversionSession session)
  {
    FilePath convertedPath = session.convertedPath();

    if (FilePath.isEmpty(convertedPath) == false)
      FileDeletion.ofDirWithContents(convertedPath.getDirOnly()).nonInteractiveFailureOK().execute();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Queue a session for conversion. If no office installation is configured,
   * the session is failed with {@link NoOfficeInstallationException} (display
   * adapters map that to the no-office message). A session that is already
   * terminal, queued, or converting is left alone: subscribers receive the
   * cached outcome or in-progress notifications through their subscriptions.
   */
  private static void enqueue(ConversionSession session)
  {
    if (session.state().isTerminal())
      return;

    if (officeHomeSupplier.get().isBlank())
    {
      session.fail(new NoOfficeInstallationException());
      return;
    }

    boolean rejectedByShutdown = false;

    synchronized (queueLock)
    {
      if (shutDown)
      {
        rejectedByShutdown = true;
      }
      else if ((queue.contains(session) == false) && (convertingSessions.contains(session) == false))
      {
        queue.addLast(session);

        if (workers.isEmpty())
          startWorkers();

        queueLock.notifyAll();
      }
    }

    // Cancel outside the lock (session callbacks must never run under it); a
    // session enqueued after shutdown would otherwise sit PENDING forever with
    // its subscribers waiting.

    if (rejectedByShutdown)
      session.cancel(new CancellationException("Office previewer shutting down"));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The sessions the conversion threads are converting, at most one per thread.
   *  Written by the threads under {@link #queueLock}; read under it by
   *  {@link #enqueue} and {@link #sessionAbandoned}. */
  private static final Set<ConversionSession> convertingSessions = new HashSet<>();

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Creates the backend and starts the conversion threads that share it, one
   *  per office process. Caller holds {@link #queueLock}. */
  private static void startWorkers()
  {
    backend = backendFactory.get();

    for (int threadNdx = 0; threadNdx < OFFICE_PROCESS_COUNT; threadNdx++)
    {
      ConversionWorker worker = new ConversionWorker(backend, threadNdx + 1);
      workers.add(worker);
      worker.start();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final class ConversionWorker extends HyperThread
  {
    private final ConverterBackend backend;

//---------------------------------------------------------------------------

    private ConversionWorker(ConverterBackend backend, int threadNum)
    {
      super("OfficePreview-" + threadNum);

      this.backend = backend;

      setDaemon(false);
    }

//---------------------------------------------------------------------------

    @Override public void run()
    {
      while (shutDown == false)
      {
        ConversionSession session;

        synchronized (queueLock)
        {
          while (queue.isEmpty() && (shutDown == false))
          {
            try { queueLock.wait(); }
            catch (InterruptedException e) { currentThread().interrupt(); return; }
          }

          if (shutDown)
            break;

          session = queue.pollFirst();
          convertingSessions.add(session);
        }

        try
        {
          convert(session);
        }
        catch (RuntimeException | Error e)
        {
          // Keep this thread alive no matter what one conversion does. The conversion
          // threads are the only threads that drain the queue and the only things that
          // can move a session to a terminal state, so letting an unchecked throwable
          // escape would strand this session on its "generating" display permanently,
          // and, once every conversion thread was gone, every session enqueued
          // afterwards, with no recovery short of restarting the application. The retry
          // loop in convert() only catches OfficeException, and JodConverter throws an
          // unchecked IllegalStateException when a conversion is submitted to an office
          // manager that is not running, as when it was stopped from another thread.

          System.out.println("Office conversion failed unexpectedly: " + getThrowableMessage(e));
          logThrowable(e);

          // fail() is a no-op once the session is terminal, so this is safe even if
          // convert() already failed or completed it before throwing.

          session.fail(e);

          converterState = ConverterState.STOPPED;  // re-evaluated on the next conversion
        }
        finally
        {
          synchronized (queueLock)
          {
            convertingSessions.remove(session);

            // A session retired meanwhile (its artifact found missing) has already
            // been taken out of the cache bookkeeping, and must not come back into it.

            if ((session.state() == ConversionState.COMPLETED) && (session.isRetired() == false))
            {
              completedLru.remove(session);  // re-add moves it to most-recent position
              completedLru.add(session);
            }
          }

          // Settles a session whose subscribers all left while it was converting
          // (sessionAbandoned leaves those to this point): a result has just
          // joined the cache, and a failure is dropped.

          if (session.retireIfUnsubscribedAndNotCompleted())
            removeSession(session.artifactKey(), session);

          trimCache();
        }
      }

      backend.stop();

      converterState = ConverterState.STOPPED;
    }

//---------------------------------------------------------------------------

    /** Converts one session's document. Runs entirely without service locks:
     *  office-manager startup and the conversion itself never block enqueuers. */
    private void convert(ConversionSession session)
    {
      String officePath = officeHomeSupplier.get();

      if (officePath.isBlank())
      {
        session.fail(new NoOfficeInstallationException());
        return;
      }

      if (backend.needsStart(officePath))
        converterState = ConverterState.STARTING;

      if (backend.ensureRunning(officePath) == false)
      {
        converterState = ConverterState.STOPPED;
        session.fail(new IOException("Office converter unavailable"));
        return;
      }

      FilePath targetFile;

      try
      {
        FilePath artifactDir = artifactDirFor(session.artifactKey());

        if (artifactDir.exists())  // stale partial output from an interrupted earlier attempt
          FileDeletion.ofDirWithContents(artifactDir).nonInteractiveFailureOK().execute();

        artifactDir.createDirectories();

        targetFile = artifactDir.resolve("preview." + (session.convertToHtml() ? "html" : "pdf"));
      }
      catch (IOException e)
      {
        session.fail(e);
        return;
      }

      session.markConverting();

      FilePath sourceFile = session.source();
      OfficeException conversionFailure = null;

      for (int attemptNdx = 0; attemptNdx < 2; attemptNdx++)
      {
        try
        {
          backend.convert(sourceFile, targetFile);

          conversionFailure = null;
          break;
        }
        catch (OfficeException e)
        {
          // When the office process is lost during a conversion, JodConverter fails the
          // task and restarts the process. A loss while the converted document is being
          // closed, which LibreOffice has shown by crashing at that point, is absorbed by
          // JodConverter itself, but the process can also be lost after the export has
          // finished writing: if the target is a structurally complete PDF, use it instead
          // of converting again. Otherwise retry against the restarted process, and only
          // fail the session if that attempt also fails. JodConverter's own task retries
          // stay off: they would convert again even when the PDF was already complete.

          if ((session.convertToHtml() == false) && officeFinishedWritingPDF(targetFile))
          {
            conversionFailure = null;
            break;
          }

          conversionFailure = e;

          if (shutDown) break;
        }
      }

      // Only now is the converter RUNNING, not as soon as ensureRunning returns:
      // the office process accepts connections before it has finished
      // initializing, and the first conversion absorbs the rest of that time
      // (observed as a long first conversion). Leaving the state STARTING until
      // here keeps the "starting office document previewer" message up through
      // that wait (markConverting's push re-derives the same progress view)
      // instead of flipping to "generating the preview" and looking stalled. The
      // artifact-directory failure above returns with it still STARTING, so the
      // next conversion still counts as the first. Set before the terminal
      // transitions so their subscribers see it.

      converterState = ConverterState.RUNNING;

      // Transitions fire subscriber callbacks (display on the FX thread,
      // extraction futures on this thread), so they happen with no service
      // lock held.

      if (shutDown && (conversionFailure != null))
        session.cancel(new CancellationException("Conversion stopped by shutdown"));
      else if (conversionFailure != null)
        session.fail(conversionFailure);
      else
        session.complete(targetFile);
    }

//---------------------------------------------------------------------------

  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** Production {@link ConverterBackend}: JodConverter driving
   *  {@link #OFFICE_PROCESS_COUNT} LibreOffice processes, a conversion going to
   *  whichever is free. {@link #ensureRunning} is synchronized, so the processes
   *  are started once when both conversion threads need them; {@link #stop()}
   *  is not, so it can break a start in progress. The fields are written by the
   *  thread that starts the processes and read by the other conversion thread
   *  and by {@code stop()} from the shutdown cleanup thread, hence volatile. */
  private static final class JodConverterBackend implements ConverterBackend
  {
    private volatile LocalOfficeManager officeManager = null;
    private volatile LocalConverter officeConverter = null;
    private volatile String managerOfficePath = null;

    @Override public boolean needsStart(String officePath)
    {
      return (officeConverter == null) || (officePath.equals(managerOfficePath) == false);
    }

    @Override public synchronized boolean ensureRunning(String officePath)
    {
      if (officePath.isBlank())
        return false;

      if (needsStart(officePath))
      {
        if (officeConverter != null)
        {
          OfficeUtils.stopQuietly(officeManager);
          officeConverter = null;
        }

        try
        {
          officeManager = newOfficeManager(officePath, OFFICE_PROCESS_COUNT);

          officeManager.start();

          officeConverter = LocalConverter.make(officeManager);
          managerOfficePath = officePath;
        }
        catch (OfficeException | IllegalStateException | IOException e)
        {
          System.out.println("Office converter could not be started: " + getThrowableMessage(e));

          OfficeUtils.stopQuietly(officeManager);

          officeConverter = null;
          return false;
        }
      }

      return true;
    }

    @Override public void convert(FilePath source, FilePath target) throws OfficeException
    {
      LocalConverter converter = officeConverter;

      // None while the other conversion thread restarts the office processes for
      // a changed installation path, or after a stop: fail like a conversion the
      // office manager refused, so the caller's retry gets its chance

      if (converter == null)
        throw new OfficeException("The office converter is not running");

      converter.convert(source.toFile()).to(target.toFile()).execute();  // JodConverter takes File
    }

    @Override public void stop()
    {
      OfficeUtils.stopQuietly(officeManager);
      officeConverter = null;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Whether the office process finished writing the PDF: the file starts with
   * the {@code %PDF-} header and contains the {@code %%EOF} trailer marker
   * near the end. LibreOffice and OpenOffice share the same single-pass PDF
   * export (common OpenOffice.org lineage): a fresh file written front to
   * back with {@code %%EOF} last, never an incremental update. So its
   * presence means the export finished even if the office process died before
   * the conversion task could report success.
   *
   * <p>Named for that producer contract on purpose: this is not a general PDF
   * completeness check and should not become one. Incrementally updated PDFs
   * carry several {@code %%EOF} markers, so for arbitrary files a trailing one
   * proves nothing; the inference is sound only for single-pass writers.
   */
  static boolean officeFinishedWritingPDF(FilePath filePath)
  {
    if (filePath.isFile() == false)
      return false;

    try (RandomAccessFile raf = new RandomAccessFile(filePath.toFile(), "r"))
    {
      long len = filePath.size();

      if (len < 32L)
        return false;

      byte[] head = new byte[5];
      raf.readFully(head);

      if ("%PDF-".equals(new String(head, StandardCharsets.US_ASCII)) == false)
        return false;

      int tailLen = (int) Math.min(1024L, len);
      byte[] tail = new byte[tailLen];

      raf.seek(len - tailLen);
      raf.readFully(tail);

      return new String(tail, StandardCharsets.US_ASCII).contains("%%EOF");
    }
    catch (IOException e)
    {
      return false;
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private static final String ARTIFACT_ROOT_PREFIX = "hnTempOfficePreview-";

  /** Root of this application instance's artifact cache. Instance-scoped so
   *  concurrent Hypernomicon instances cannot delete each other's artifacts. */
  private static FilePath artifactRoot()
  {
    return tempDir().resolve(ARTIFACT_ROOT_PREFIX + InterProcClient.getInstanceID());
  }

//---------------------------------------------------------------------------

  /** Directory holding the artifact for the given key: one directory per
   *  content identity, deterministic so an interrupted conversion's partial
   *  output is found and cleared on retry. */
  private static FilePath artifactDirFor(ArtifactKey key)
  {
    int hash = Objects.hash(key.sourceFile().toString().toLowerCase(), key.size(), key.modified(), key.convertToHtml());

    return artifactRoot().resolve("artifact" + Integer.toHexString(hash));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Shuts the service down: fails queued sessions, cancels the registry,
   * stops the office processes on a background thread, and deletes this
   * instance's artifact cache directory.
   */
  static void shutdown()
  {
    List<ConversionSession> toCancel;
    ConverterBackend backendToStop;

    synchronized (queueLock)
    {
      shutDown = true;
      queue.clear();
      completedLru.clear();
      toCancel = new ArrayList<>(sessions.values());
      backendToStop = backend;
      queueLock.notifyAll();
    }

    // Cancel outside the lock so callbacks don't deadlock on it.

    for (ConversionSession session : toCancel)
      session.cancel(new CancellationException("Office previewer shutting down"));

    sessions.clear();

    cleanupThread = new HyperThread("OfficePreviewCleanup", () ->
    {
      if (backendToStop != null)
        backendToStop.stop();  // breaks any in-flight conversions rather than waiting them out

      FilePath root = artifactRoot();

      if (root.exists())
        FileDeletion.ofDirWithContents(root).nonInteractiveFailureOK().execute();
    });

    cleanupThread.start();
  }

  /** Captured so {@link #resetForTesting()} can wait out the asynchronous
   *  cache-directory deletion between tests. */
  private static volatile Thread cleanupThread = null;

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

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

package org.hypernomicon;

import static org.hypernomicon.util.UIUtil.*;
import static org.hypernomicon.util.Util.*;

import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Consumer;

import org.hypernomicon.dialogs.ProgressDlgCtrlr;
import org.hypernomicon.model.Exceptions.*;

import javafx.application.Platform;
import javafx.beans.property.*;
import javafx.concurrent.Task;
import javafx.concurrent.WorkerStateEvent;
import javafx.concurrent.Worker.State;
import javafx.event.EventHandler;

//---------------------------------------------------------------------------

public abstract class HyperTask
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static class HyperThread extends Thread
  {
    protected HyperThread(String name                   ) { super(          newThreadName(name)); }
    public    HyperThread(String name, Runnable runnable) { super(runnable, newThreadName(name)); }

    /**
     * Private so that {@link HyperTask#startWithNewThread()}, which checks the task's
     * state first, is the only way to give a task its thread.
     */
    private HyperThread(HyperTask task)
    {
      super(task.innerTask, newThreadName(task.threadName));
      task.thread = this;
    }

    /**
     * Fluent form of {@link #setDaemon(boolean) setDaemon(true)}, which returns void: lets a thread be
     * constructed, marked as a daemon, and then returned or started within a single expression.
     * Like {@code setDaemon}, it must be called before the thread is started.
     * @return This HyperThread
     */
    public HyperThread asDaemon()
    {
      setDaemon(true);
      return this;
    }

    /**
     * Fluent form of {@link #setPriority(int)}, which returns void; the counterpart of {@link #asDaemon()}.
     * @param priority The priority to give this thread, from {@link Thread#MIN_PRIORITY} to {@link Thread#MAX_PRIORITY}
     * @return This HyperThread
     */
    public HyperThread atPriority(int priority)
    {
      setPriority(priority);
      return this;
    }

    private static final ConcurrentHashMap<String, Integer> threadNameBaseToNum = new ConcurrentHashMap<>();

    private static String newThreadName(String base)
    {
      int num = threadNameBaseToNum.merge(base, 0, (oldVal, v) -> oldVal + 1);

      return "Hypernomicon-" + base + '-' + num;
    }

    public static boolean isRunning(HyperThread thread)
    {
      return (thread != null) && thread.isAlive();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final class InnerTask extends Task<Void>
  {
    private final String startingMessage;
    private final boolean withProgressUpdates;

    private boolean silent = false;

    private InnerTask(String startingMessage, boolean withProgressUpdates)
    {
      this.startingMessage = startingMessage;
      this.withProgressUpdates = withProgressUpdates;
    }

    @Override protected Void call() throws HyperDataException
    {
      updateMessage(startingMessage);
      updateProgress(withProgressUpdates ? 0 : -1, 1);

      try
      {
        HyperTask.this.call();
      }
      catch (CancelledTaskException e)
      {
        cancel();
      }
      catch (Exception e)
      {
        // If the task was cancelled (e.g., thread interrupted during I/O),
        // treat any resulting exception as cancellation, not failure

        if (isCancelled())
          return null;

        throw e;
      }

      return null;
    }

    @Override protected void updateProgress(double cur, double total) { super.updateProgress(cur, total); } // Make visible to outer class
    @Override protected void updateMessage(String message)            { super.updateMessage(message);     } // Make visible to outer class

    @Override protected void failed()
    {
      if (silent) return;

      Throwable e = getException();

      // Both popups are posted instead of shown here, although this already runs on the FX thread.
      // The done handlers have just hidden the progress dialog, but its showModal has not returned,
      // so it is still the outermost stage in ui.windows, and UIUtil.showAndWait would give a popup
      // shown now no owner (it drops an owner that is not showing). Posting the popup also lets the
      // caller unwind first: runWithProgressDialog returns FAILED before the popup appears.

      if (e instanceof HyperDataException)
        Platform.runLater(() -> errorPopup(e));
      else if (e != null)
      {
        // Not a failure the task anticipated: keep the stack trace for diagnosis, and tell the
        // user as well. Callers see only the FAILED state, so without a popup a save, load or
        // sync that died this way would look as though nothing had happened.

        logThrowable(e);
        Platform.runLater(() -> errorPopup("An unexpected error occurred: " + getThrowableMessage(e)));
      }
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Create task
   * @param threadName Name to use for thread
   * @param withProgressUpdates If true, the progress bar will show the progress. If false, it will show the indeterminate animation.
   */
  public HyperTask(String threadName, boolean withProgressUpdates)
  {
    this(threadName, "Working...", withProgressUpdates);
  }

  /**
   * Create task
   * @param threadName Name to use for thread
   * @param message Description of work being done shown on progress dialog
   */
  public HyperTask(String threadName, String message)
  {
    this(threadName, message, true);
  }

  /**
   * Create task
   * @param threadName Name to use for thread
   * @param message Description of work being done shown on progress dialog
   * @param withProgressUpdates If true, the progress bar will show the progress. If false, it will show the indeterminate animation.
   */
  public HyperTask(String threadName, String message, boolean withProgressUpdates)
  {
    this(threadName, message, 1, withProgressUpdates);
  }

  /**
   * Create task
   * @param threadName Name to use for thread
   * @param message Description of work being done shown on progress dialog
   * @param totalCount Total progress units
   */
  public HyperTask(String threadName, String message, long totalCount)
  {
    this(threadName, message, totalCount, true);
  }

//---------------------------------------------------------------------------

  /**
   * Create task
   * @param threadName Name to use for thread
   * @param message Description of work being done shown on progress dialog
   * @param totalCount Total progress units
   * @param withProgressUpdates If true, the progress bar will show the progress. If false, it will show the indeterminate animation.
   */
  private HyperTask(String threadName, String message, long totalCount, boolean withProgressUpdates)
  {
    this.threadName = threadName;
    this.totalCount = totalCount;

    innerTask = new InnerTask(message, withProgressUpdates);
  }

//---------------------------------------------------------------------------

  private final InnerTask innerTask;
  private final List<String> additionalMessages = new ArrayList<>();
  private final String threadName;

  private volatile HyperThread thread;
  private boolean skippable = false, initialized = false, showDialogImmediately = false,
                  waitOnCancel = true, daemonThread = false;
  private long dialogDelayMillis = -1;  // -1 means use default

  // A cancel and the point of no return are decided against each other under cancelLock, so that
  // at most one of them takes effect: see cancel() and passPointOfNoReturn()

  private final Object cancelLock = new Object();
  private boolean cancelAccepted = false, pastPointOfNoReturn = false;
  private final ReadOnlyBooleanWrapper cancellable = new ReadOnlyBooleanWrapper(true);  // Only changed on the FX thread

  /**
   * If completedCount is negative, then the progress will be shown as indeterminate, regardless of what totalCount is.
   * This is due to the behavior of how the Task class uses its corresponding properties.
   */
  public long completedCount = 0, totalCount;

  protected abstract void call() throws HyperDataException, CancelledTaskException;

  public Throwable getException()             { return innerTask.getException(); }
  public State getState()                     { return innerTask.getState(); }
  public List<String> getAdditionalMessages() { return Collections.unmodifiableList(additionalMessages); }
  public boolean getSkippable()               { return skippable; }
  public boolean getShowDialogImmediately()   { return showDialogImmediately; }
  public long    getDialogDelayMillis()       { return dialogDelayMillis; }
  public boolean getWaitOnCancel()            { return waitOnCancel; }
  public boolean threadIsAlive()              { return HyperThread.isRunning(thread); }
  public boolean isRunning()                  { return innerTask.isRunning(); }
  public boolean isCancelled()                { return innerTask.isCancelled(); }
  public boolean isDone()                     { return innerTask.isDone(); }
  public boolean willHaveProgressUpdates()    { return innerTask.withProgressUpdates; }

  public ReadOnlyStringProperty  messageProperty    () { return innerTask.messageProperty (); }
  public ReadOnlyDoubleProperty  progressProperty   () { return innerTask.progressProperty(); }
  public ReadOnlyBooleanProperty cancellableProperty() { return cancellable.getReadOnlyProperty(); }

  protected void incrementAndUpdateProgress() throws CancelledTaskException { completedCount++; updateProgress(); }

  private void updateProgress() throws CancelledTaskException { updateProgress(completedCount, totalCount); }

  /**
   * Update the message displayed on the progress dialog mid-task. Useful for
   * surfacing transient status changes that don't correspond to progress increments.
   * @param message The message to display
   */
  public void updateMessage(String message) { innerTask.updateMessage(message); }

  /**
   * Run the specified task while showing progress updates in a progress dialog.
   * This method blocks execution in the calling thread until the task completes.
   *
   * <p>The task may already be running when this method is called.
   * If it is not, it will be started automatically.</p>
   *
   * <p>If the task was already running, and the user clicks Cancel or Skip,
   * this method does not tell the task to cancel or terminate; this should
   * be handled by the caller.</p>
   *
   * <p>To show an indeterminate animation in the progress dialog, pass <code>false</code> for the
   * <code>withProgressUpdates</code> parameter in the {@link HyperTask} constructor.</p>
   * @return The final {@link State} of the task.
   */
  public State runWithProgressDialog() { return ProgressDlgCtrlr.performTask(this); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Terminates execution of this task. The task is marked as cancelled first, and then its
   * thread is interrupted (JavaFX's {@code Task.cancel()} does both), which wakes it from a
   * sleep or a wait and breaks off interruptible I/O such as an HTTP request in progress.
   * Because the cancellation is recorded before the interrupt arrives, a check of
   * {@link #isCancelled()} made once the thread wakes always finds it.
   * <p>
   * A task that has passed its point of no return (see {@link #passPointOfNoReturn()}) refuses:
   * it is neither marked as cancelled nor interrupted, and runs to the end.
   * @return false if the task refused, true otherwise
   */
  public boolean cancel()
  {
    synchronized (cancelLock)
    {
      if (pastPointOfNoReturn) return false;

      cancelAccepted = true;
    }

    // Not under the lock: on the FX thread, this runs the done handlers, which can wait for the task's thread to die

    innerTask.cancel();
    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Marks the point in {@link #call()} after which the task must not be stopped, because
   * stopping would leave inconsistent what it has done so far (such as writing a set of files
   * that must match one another). A cancel made before this point is raised here; one made
   * after it is refused (see {@link #cancel()}). The progress dialog then disables Cancel and
   * Skip and ignores the window's close button.
   * @throws CancelledTaskException if the task was cancelled before reaching this point
   */
  protected final void passPointOfNoReturn() throws CancelledTaskException
  {
    synchronized (cancelLock)
    {
      if (cancelAccepted) throw new CancelledTaskException();

      pastPointOfNoReturn = true;
    }

    runInFXThread(() -> cancellable.set(false));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void incrementAndUpdateProgress(int updateInterval) throws CancelledTaskException
  {
    if ((++completedCount % updateInterval) == 0)
      updateProgress();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void updateProgress(double cur, double total) throws CancelledTaskException
  {
    innerTask.updateProgress(cur, total);
    throwExceptionIfCancelled(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Waits until the FX thread has run everything posted to it so far, then raises a cancellation
   * made in the meantime. For a task whose work posts runnables to the FX thread faster than that
   * thread can run them (while records are brought online, every relation change posts the tree's
   * update handlers): called every so many units of work, it keeps the FX queue short, so the
   * progress dialog stays responsive and its progress reflects that work as well, and the task ends
   * only once the FX thread has finished what the task gave it. Returns at once when called on the
   * FX thread. The FX-side counterpart is {@link org.hypernomicon.util.Util#pauseAndWaitForRunLaters()}.
   * @throws CancelledTaskException if the task was cancelled before or during the wait
   */
  public void waitForFXThread() throws CancelledTaskException
  {
    runInFXThread(() -> {}, true);

    throwExceptionIfCancelled(this);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * {@link #incrementAndUpdateProgress(int)}, and after every {@code fxWaitInterval} completed units,
   * {@link #waitForFXThread()}.
   * @param updateInterval The number of completed units between progress updates
   * @param fxWaitInterval The number of completed units between waits for the FX thread
   * @throws CancelledTaskException if the task was cancelled before or during a wait
   */
  public void incrementAndUpdateProgress(int updateInterval, int fxWaitInterval) throws CancelledTaskException
  {
    incrementAndUpdateProgress(updateInterval);

    if ((completedCount % fxWaitInterval) == 0)
      waitForFXThread();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Prevent further changes to progress dialog configuration.
   * <p>
   * This should only be called from ProgressDlgCtrlr
   */
  public void setInitialized() { initialized = true; }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If true, then if an exception is thrown during the task's <code>call</code> method,
   * no popup will be shown and the exception will not automatically be logged.
   * @param silent Whether to report exceptions
   * @return This HyperTask
   */
  public HyperTask setSilent(boolean silent)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    innerTask.silent = silent;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Add an additional message to be shown on the progress popup window
   * @param message The message
   * @return This HyperTask
   */
  public HyperTask addMessage(String message)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    additionalMessages.add(message);
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If true, a "Skip" button will appear in addition to the Cancel button. If "Skip"
   * is pressed, the task will stop running early (the same as if Cancel was clicked)
   * but the progress dialog's showModal method will return true (as if OK was clicked).
   * @param skippable Whether the "Skip" button should be shown
   * @return This HyperTask
   */
  public HyperTask setSkippable(boolean skippable)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    this.skippable = skippable;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If true, the progress dialog will be shown immediately when the task starts.
   * If false (the default), the dialog display is delayed to avoid UI flicker
   * for quick operations.
   * <p>
   * Set this to true for tasks that are known to take a long time and queue
   * many Platform.runLater calls during execution, which could otherwise cause
   * the delay loop to process those calls and become unresponsive.
   * @param showDialogImmediately Whether to skip the dialog delay
   * @return This HyperTask
   */
  public HyperTask setShowDialogImmediately(boolean showDialogImmediately)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    this.showDialogImmediately = showDialogImmediately;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Set a custom delay in milliseconds before the progress dialog is shown.
   * If not set (or set to a negative value), the default threshold from
   * {@link ProgressDlgCtrlr} will be used.
   * @param delayMillis The delay in milliseconds, or -1 to use the default
   * @return This HyperTask
   */
  public HyperTask setDialogDelayMillis(long delayMillis)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    this.dialogDelayMillis = delayMillis;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If true (the default), {@link ProgressDlgCtrlr#performTask} will join the
   * task's thread after the dialog closes via cancel/skip, blocking the caller
   * until the thread actually dies. If false, the task is signaled to cancel
   * but the caller does not wait. Useful when the task wraps work that may
   * not respond promptly to {@link Thread#interrupt()} and the caller would
   * rather abandon a stale task than block on it.
   * <p>
   * When set to false, callers should typically also set
   * {@link #setDaemonThread(boolean) daemonThread} to true so a still-running
   * orphan task does not block JVM exit.
   * @param waitOnCancel Whether the dialog driver should wait for the thread
   * @return This HyperTask
   */
  public HyperTask setWaitOnCancel(boolean waitOnCancel)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    this.waitOnCancel = waitOnCancel;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * If true, the task's thread will be created as a daemon thread, so it does
   * not block JVM exit. Default false.
   * <p>
   * Pairs naturally with {@link #setWaitOnCancel(boolean) waitOnCancel}=false:
   * a cancelled-but-still-running orphan task on a daemon thread will simply
   * be killed by JVM exit if it is still alive at shutdown.
   * @param daemonThread Whether the task's thread should be a daemon thread
   * @return This HyperTask
   */
  public HyperTask setDaemonThread(boolean daemonThread)
  {
    if (initialized) throw new IllegalStateException("Already initialized");

    this.daemonThread = daemonThread;
    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private synchronized void waitUntilThreadDies()
  {
    if ((thread == null) || (thread.isAlive() == false)) return;

    try
    {
      thread.join();
    }
    catch (InterruptedException e)
    {
      Thread.currentThread().interrupt();
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Terminates execution of this task and waits for the thread to die. A task that has passed
   * its point of no return refuses (see {@link #cancel()}); this then returns at once, without
   * waiting.
   * @return false if the task refused, true otherwise
   */
  public boolean cancelAndWait()
  {
    if (cancel() == false) return false;

    waitUntilThreadDies();
    return true;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public static void throwExceptionIfCancelled(HyperTask task) throws CancelledTaskException
  {
    if ((task != null) && task.isCancelled())
      throw new CancelledTaskException();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public void startWithNewThread()
  {
    initialized = true;

    if (getState() != State.READY)
      throw new IllegalStateException("Can only start a task in the READY state. Was in state " + getState());

    if (thread != null)
      throw new IllegalStateException("Task already has thread.");

    HyperThread newThread = new HyperThread(this);

    if (daemonThread)
      newThread.setDaemon(true);

    newThread.start();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Shorthand for {@link #setDaemonThread(boolean)} followed by {@link #startWithNewThread()}.
   * @param daemonThread Whether the task's thread should be a daemon thread
   */
  public void startWithNewThread(boolean daemonThread)
  {
    setDaemonThread(daemonThread);
    startWithNewThread();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Add a handler that will run after the task is finished, regardless of whether
   * it was cancelled, failed, or succeeded.
   * <p>
   * The handler runs after both (1) the task reaches a final state, and (2) the
   * task thread is no longer alive.
   * <p>
   * Multiple handlers can be added by calling this method multiple times. Handlers
   * are chained: each new handler wraps the previous one, so all handlers run in
   * registration order (first added runs first). The first handler in the chain
   * waits for the thread to die, guaranteeing all subsequent handlers also run
   * after the thread is dead.
   * <p>
   * The final state is passed as a parameter to the handler.
   * <p>
   * Unlike the methods that configure the progress dialog, this may be called after
   * the task has started: {@link ProgressDlgCtrlr} adds its close handler to a task
   * that is already running. A handler added after the task has finished never runs.
   * @param hndlr The handler
   * @return This HyperTask
   */
  public HyperTask addDoneHandler(Consumer<State> hndlr)
  {
    EventHandler<WorkerStateEvent> successHndlr = innerTask.getOnSucceeded(),
                                   failHndlr    = innerTask.getOnFailed(),
                                   cancelHndlr  = innerTask.getOnCancelled();

    innerTask.setOnSucceeded(e ->
    {
      if (successHndlr != null)
        successHndlr.handle(e);
      else
        waitUntilThreadDies();

      hndlr.accept(State.SUCCEEDED);
    });

    innerTask.setOnFailed(e ->
    {
      if (failHndlr != null)
        failHndlr.handle(e);
      else
        waitUntilThreadDies();

      hndlr.accept(State.FAILED);
    });

    // For cancellation, honor waitOnCancel: if the caller has opted out of
    // waiting for the thread to die (because the underlying work doesn't
    // respond promptly to Thread.interrupt()), don't block the FX thread here
    // either. The orphan thread will run to natural completion in the
    // background; subsequent done handlers run while it's still alive, which
    // is fine because the task is already in CANCELLED state and its result
    // is being discarded.

    innerTask.setOnCancelled(e ->
    {
      if (cancelHndlr != null)
        cancelHndlr.handle(e);
      else if (waitOnCancel)
        waitUntilThreadDies();

      hndlr.accept(State.CANCELLED);
    });

    return this;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

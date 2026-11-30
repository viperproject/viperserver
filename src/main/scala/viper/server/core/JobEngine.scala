// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{LinkedBlockingQueue, ScheduledFuture, ScheduledThreadPoolExecutor, TimeUnit}

import viper.server.vsi.{Envelope, MessageStreamingTask}
import viper.silver.reporter.Message

import scala.collection.mutable
import scala.concurrent.duration._
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.control.{ControlThrowable, NonFatal}
import scala.util.{Failure, Success, Try}

private[server] sealed abstract class JobKind(val index: Int, val tag: String)
private[server] object JobKind {
  case object Ast extends JobKind(0, "ast")
  case object Verification extends JobKind(1, "ver")
}

/** Runs jobs without actors: it counts them against the limit, runs their tasks on the job pool,
  * hands what they report to their listeners, cancels them and stops them all.
  *
  * Locks: the engine has one lock (slots, the jobs on record, stopping) and every job has one
  * (its state and its queue). No thread ever holds two of them.
  *
  * @param maxActiveJobs how many jobs of each kind may count at once
  * @param execute hands a job's task to the job pool; throws if the pool refuses it
  * @param unpack takes a message out of the envelope in which a task reports it
  * @param logError where a failing listener is logged
  * @param logWarning where a cancelled job is logged whose task does not return
  * @param cancelLimit how long the task of a cancelled job may take to return before that is logged
  */
private[server] final class JobEngine(val maxActiveJobs: Int,
                                      execute: Runnable => Unit,
                                      private[core] val unpack: Envelope => Message,
                                      logError: (String, Throwable) => Unit,
                                      logWarning: String => Unit,
                                      private[core] val cancelLimit: FiniteDuration = JobEngine.defaultLimit) {

  private val lock = new Object
  // all guarded by `lock`:
  private val active = Array(0, 0)
  private val nextId = Array(0, 0)
  /** every job whose task may still be running, which can be longer than it counts */
  private val onRecord = mutable.LinkedHashSet[EngineJob[_]]()
  private var stopping: Option[Future[List[String]]] = None

  def activeJobs(kind: JobKind): Int = lock.synchronized(active(kind.index))

  /** Submits a job whose task exists. None if the limit is reached. Throws if the engine has been
    * stopped or the job cannot be started; nothing is left behind then and the listener is not called.
    */
  def submit[R](kind: JobKind, task: MessageStreamingTask[R], listener: JobListener[R],
                freeSlotOnCancel: Boolean): Option[Job[R]] =
    admit[R](kind, listener, freeSlotOnCancel).map { job =>
      job.startNow(task)
      job
    }

  /** Submits a job whose task can only be made once `input` is there. The job counts and can be
    * cancelled from now on, and it takes no thread of the job pool while it waits. If `input`
    * yields nothing, the job ends as `Completed(empty)` without having reported anything.
    */
  def submitWaiting[I, R](kind: JobKind, input: Future[Option[I]], mkTask: I => MessageStreamingTask[R], empty: R,
                          listener: JobListener[R], freeSlotOnCancel: Boolean): Option[Job[R]] =
    admit[R](kind, listener, freeSlotOnCancel).map { job =>
      // not on the job pool: there the reaction would wait behind the running jobs, and it would
      // be lost once the pool has been shut down
      input.onComplete(result => job.inputArrived(result, mkTask, empty))(ExecutionContext.parasitic)
      job
    }

  private def admit[R](kind: JobKind, listener: JobListener[R], freeSlotOnCancel: Boolean): Option[EngineJob[R]] = {
    val admitted = lock.synchronized {
      if (stopping.isDefined) throw new IllegalStateException("Instance of ViperCoreServer already stopped")
      if (active(kind.index) >= maxActiveJobs) {
        None
      } else {
        active(kind.index) += 1
        val id = nextId(kind.index)
        nextId(kind.index) += 1
        val job = new EngineJob[R](this, kind, id, listener, freeSlotOnCancel)
        onRecord += job
        Some(job)
      }
    }
    admitted.foreach { job =>
      try job.startDelivery() catch {
        case e: Throwable =>
          // e.g. no thread can be created
          release(job)
          throw e
      }
    }
    admitted
  }

  private[server] def runOnPool(runnable: Runnable): Unit = execute(runnable)

  private[server] def logFailure(what: String, cause: Throwable): Unit =
    try logError(what, cause) catch { case NonFatal(_) => }

  private[server] def warn(what: String): Unit =
    try logWarning(what) catch { case NonFatal(_) => }

  /** the job no longer counts */
  private[server] def freeSlot(job: EngineJob[_]): Unit = lock.synchronized {
    if (job.holdsSlot) {
      job.holdsSlot = false
      active(job.kind.index) -= 1
    }
  }

  /** the job's task has returned, or will never run */
  private[server] def release(job: EngineJob[_]): Unit = lock.synchronized {
    freeSlot(job)
    onRecord -= job
  }

  /** Cancels every job and refuses new ones from now on. The future never fails. It completes when
    * the task of every job has returned, or when `limit` has passed, and it then names the jobs
    * whose tasks have not returned. A second call returns the same future.
    */
  def stop(limit: FiniteDuration): Future[List[String]] = {
    val promise = Promise[List[String]]()
    val earlierOrJobs = lock.synchronized {
      stopping match {
        case Some(earlier) => Left(earlier)
        case None =>
          stopping = Some(promise.future)
          Right(onRecord.toList)
      }
    }
    earlierOrJobs match {
      case Left(earlier) => earlier
      case Right(jobs) =>
        // outside the lock: a job that ends takes it
        jobs.foreach(_.cancel())
        awaitReturn(jobs, limit, promise)
        promise.future
    }
  }

  private def awaitReturn(jobs: List[EngineJob[_]], limit: FiniteDuration, promise: Promise[List[String]]): Unit = {
    if (jobs.isEmpty) {
      promise.success(Nil)
    } else {
      val atLimit = JobEngine.after(limit) {
        promise.trySuccess(jobs.filterNot(_.finished.isCompleted).map(job => s"${job.name} has not ended."))
      }
      val running = new AtomicInteger(jobs.size)
      jobs.foreach(_.finished.onComplete(_ =>
        if (running.decrementAndGet() == 0) {
          atLimit.cancel(false)
          promise.trySuccess(Nil)
        }
      )(ExecutionContext.parasitic))
    }
  }
}

private[server] object JobEngine {

  /** how long `stop()` waits for the tasks of the jobs it cancels, and how long the task of a
    * cancelled job may take to return before that is logged
    */
  val defaultLimit: FiniteDuration = 5.seconds

  /** One thread for all engines, for the two limits above. It is a daemon thread and is never
    * stopped. What it runs is short and does not block.
    */
  private lazy val timer: ScheduledThreadPoolExecutor = {
    val executor = new ScheduledThreadPoolExecutor(1, (runnable: Runnable) => {
      val thread = new Thread(runnable, "job-engine-timer")
      thread.setDaemon(true)
      thread
    })
    executor.setRemoveOnCancelPolicy(true)
    executor
  }

  private[core] def after(delay: FiniteDuration)(body: => Unit): ScheduledFuture[_] =
    timer.schedule((() => try body catch { case NonFatal(_) => }): Runnable, delay.toNanos, TimeUnit.NANOSECONDS)
}

/** what the engine hands to the job pool: the task of one job with the engine's bookkeeping around it */
private[server] final class JobRun(body: () => Unit) extends Runnable {
  override def run(): Unit = body()
}

private[server] object EngineJob {
  sealed trait Phase
  /** the task cannot be made yet */
  case object Waiting extends Phase
  /** the task has been handed to the job pool and has not started */
  case object Queued extends Phase
  case object Running extends Phase
  /** the task has returned, or it will never run; how the job ends has been decided */
  case object Over extends Phase

  sealed trait Event
  final case class Report(msg: Envelope) extends Event
  final case class End(outcome: JobOutcome[Any]) extends Event
  /** ends the delivery of a job that was never handed out */
  case object Quit extends Event
}

private[server] final class EngineJob[R](engine: JobEngine, val kind: JobKind, val id: Int,
                                         listener: JobListener[R], freeSlotOnCancel: Boolean) extends Job[R] {
  import EngineJob._

  val name: String = s"${kind.tag}_id_$id"

  /** guarded by the engine's lock */
  private[server] var holdsSlot: Boolean = true

  private val lock = new Object
  // all guarded by `lock`:
  private var phase: Phase = Waiting
  private var cancelled = false
  private var runner: Thread = _
  private var reportsClosed = false

  private val queue = new LinkedBlockingQueue[Event]()
  private val finishedPromise = Promise[JobOutcome[R]]()
  private val donePromise = Promise[JobOutcome[R]]()

  override def finished: Future[JobOutcome[R]] = finishedPromise.future
  override def done: Future[JobOutcome[R]] = donePromise.future

  // ---------------------------------------------------------------------------------------------
  // starting

  private[server] def startNow(task: MessageStreamingTask[R]): Unit = {
    // a `stop()` can have cancelled the job already; it is then handed out as it is
    if (become(Waiting, Queued)) {
      try {
        start(task)
      } catch {
        case e: Throwable =>
          if (become(Queued, Over)) {
            // e.g. the pool has been shut down. The job is not handed out:
            lock.synchronized { reportsClosed = true; queue.offer(Quit) }
            engine.release(this)
            throw e
          }
          // otherwise a `stop()` has cancelled the job meanwhile, and it has ended as cancelled
      }
    }
  }

  private[server] def inputArrived[I](input: Try[Option[I]], mkTask: I => MessageStreamingTask[R], empty: R): Unit = input match {
    case Success(Some(in)) =>
      if (become(Waiting, Queued)) {
        try start(mkTask(in)) catch {
          case e: Throwable => if (become(Queued, Over)) end(JobOutcome.Failed(e))
        }
      }
    case Success(None) => if (become(Waiting, Over)) end(JobOutcome.Completed(empty))
    case Failure(_: JobCancelledException) => if (become(Waiting, Over)) end(JobOutcome.Cancelled)
    case Failure(cause) => if (become(Waiting, Over)) end(JobOutcome.Failed(cause))
  }

  private def start(task: MessageStreamingTask[R]): Unit = {
    task.setSink(report)
    engine.runOnPool(new JobRun(() => run(task)))
  }

  /** false, and nothing changes, if the job is not in phase `from` */
  private def become(from: Phase, to: Phase): Boolean = lock.synchronized {
    if (phase == from) { phase = to; true } else false
  }

  // ---------------------------------------------------------------------------------------------
  // running; on a thread of the job pool

  private def run(task: MessageStreamingTask[R]): Unit = {
    val start = lock.synchronized {
      if (phase == Queued) { phase = Running; runner = Thread.currentThread(); true } else false
    }
    if (start) {
      // After a cancel the interrupt flag of this thread is often still set when the task returns.
      // Nothing from here on may be aborted by it.
      val natural: JobOutcome[R] = try JobOutcome.Completed(task.call()) catch { case e: Throwable => JobOutcome.Failed(e) }
      val outcome = lock.synchronized {
        phase = Over
        runner = null
        // No interrupt is sent to this thread on behalf of this job from now on, and the one that
        // may have been sent does not reach what this thread runs next: whatever reacts to the
        // end of the job, and the next job.
        Thread.interrupted()
        if (cancelled) JobOutcome.Cancelled else natural
      }
      end(outcome)
    }
  }

  /** Called by the task, from any of its threads. Never waits for the listener. */
  private def report(msg: Envelope): Unit = {
    lock.synchronized {
      if (reportsClosed) throw new IllegalStateException("the job has already ended")
      queue.offer(Report(msg))
    }
    // a cancelled job that does not look at its interrupt flag stops at its next report
    if (Thread.interrupted()) throw new InterruptedException()
  }

  // ---------------------------------------------------------------------------------------------
  // ending

  override def cancel(): Boolean = {
    // None: this call does not cancel the job. Some(true): it does, and the task will never run.
    // Some(false): it does, and the running task has been interrupted.
    val neverRuns: Option[Boolean] = lock.synchronized {
      if (phase == Over || cancelled) {
        None
      } else {
        cancelled = true
        if (phase == Running) {
          runner.interrupt()
          Some(false)
        } else {
          phase = Over
          Some(true)
        }
      }
    }
    neverRuns.foreach { never =>
      if (freeSlotOnCancel) engine.freeSlot(this)
      if (never) {
        // a job that never runs has no thread of its own to report its end
        end(JobOutcome.Cancelled)
      } else {
        // Nothing can make a task return. Until it does, the job is not over and keeps its thread
        // of the job pool, which is at least put on record:
        val limit = engine.cancelLimit
        JobEngine.after(limit) {
          if (!finishedPromise.isCompleted) {
            engine.warn(s"$name was cancelled $limit ago and its task has not returned. It keeps its thread of the job pool until it does.")
          }
        }
      }
    }
    neverRuns.isDefined
  }

  /** called exactly once, by whoever moved the job to `Over` */
  private def end(outcome: JobOutcome[R]): Unit = {
    engine.release(this)
    lock.synchronized {
      reportsClosed = true
      queue.offer(End(outcome))
    }
    finishedPromise.success(outcome)
  }

  // ---------------------------------------------------------------------------------------------
  // delivery; on the job's own thread

  private[server] def startDelivery(): Unit = {
    val thread = new Thread(() => deliver(), s"$name-delivery")
    thread.setDaemon(true)
    thread.start()
  }

  private def deliver(): Unit = {
    var open = true
    while (open) {
      take() match {
        case Report(msg) => calling("onMessage")(listener.onMessage(engine.unpack(msg)))
        case End(outcome) =>
          val ended = outcome.asInstanceOf[JobOutcome[R]]
          calling("onDone")(listener.onDone(ended))
          donePromise.success(ended)
          open = false
        case Quit => open = false
      }
    }
  }

  private def take(): Event = {
    while (true) {
      try return queue.take() catch { case _: InterruptedException => }
    }
    throw new IllegalStateException("unreachable")
  }

  private def calling(what: String)(call: => Unit): Unit =
    try call catch {
      case e @ (NonFatal(_) | _: InterruptedException | _: ControlThrowable) =>
        engine.logFailure(s"The listener of $name threw in $what.", e)
      case fatal: Throwable =>
        // a server that ran on could keep a half-processed result
        try engine.logFailure(s"The listener of $name failed fatally in $what; the JVM is halted.", fatal)
        finally Runtime.getRuntime.halt(255)
    } finally {
      // a listener may return with the flag set, and `take` would then throw although an event is waiting
      Thread.interrupted()
    }
}

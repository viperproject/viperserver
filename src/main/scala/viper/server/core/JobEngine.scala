// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import java.util.concurrent.{ExecutionException, Executors, FutureTask}

import viper.server.vsi.{Envelope, MessageStreamingTask}
import viper.silver.reporter.Message

import scala.collection.mutable
import scala.concurrent.ExecutionContext
import scala.util.control.{ControlThrowable, NonFatal}

private[server] sealed abstract class JobKind(val index: Int, val tag: String)
private[server] object JobKind {
  case object Ast extends JobKind(0, "ast")
  case object Verification extends JobKind(1, "ver")
}

/** Runs jobs without actors: it counts them against the limit, runs their tasks on the job pool,
  * hands what they report to their listeners, cancels them and stops them all.
  *
  * Locks: the engine has one lock (the jobs on record, stopping) and every job has one (the
  * order of its reports and its end). No thread ever holds two of them.
  *
  * @param maxActiveJobs how many jobs of each kind may count at once
  * @param pool the job pool, which runs the tasks; its `execute` throws if it refuses one
  * @param unpack takes a message out of the envelope in which a task reports it
  * @param logError where a failing listener is logged
  */
private[server] final class JobEngine(maxActiveJobs: Int,
                                      private[core] val pool: ExecutionContext,
                                      private[core] val unpack: Envelope => Message,
                                      private[core] val logError: (String, Throwable) => Unit) {

  private val lock = new Object
  // all guarded by `lock`:
  private val nextId = Array(0, 0)
  /** every job that counts: from its submission until its end is reported */
  private val onRecord = mutable.LinkedHashSet[EngineJob[_]]()
  private var stopped = false

  /** Submits a job whose task exists. None if the limit is reached. Throws if the engine has been
    * stopped or the job cannot be started; nothing is left behind then and the listener is not called.
    */
  def submit[R](kind: JobKind, task: MessageStreamingTask[R], listener: JobListener[R]): Option[Job[R]] =
    admit[R](kind, task, listener).map { job =>
      job.start()
      job
    }

  private def admit[R](kind: JobKind, task: MessageStreamingTask[R], listener: JobListener[R]): Option[EngineJob[R]] = lock.synchronized {
    if (stopped) throw new IllegalStateException("Instance of ViperCoreServer already stopped")
    if (onRecord.count(_.kind == kind) >= maxActiveJobs) {
      None
    } else {
      val id = nextId(kind.index)
      nextId(kind.index) += 1
      val job = new EngineJob[R](this, kind, id, task, listener)
      onRecord += job
      Some(job)
    }
  }

  /** the end of the job is reported: the job no longer counts */
  private[server] def release(job: EngineJob[_]): Unit = lock.synchronized {
    onRecord.remove(job)
    ()
  }

  /** Cancels every job and refuses new ones from now on. It does not wait for the jobs to end. */
  def stop(): Unit = {
    val jobs = lock.synchronized {
      stopped = true
      onRecord.toList
    }
    jobs.foreach(_.cancel())
  }
}

private[server] final class EngineJob[R](engine: JobEngine, val kind: JobKind, val id: Int,
                                         task: MessageStreamingTask[R], listener: JobListener[R]) extends Job[R] {

  val name: String = s"${kind.tag}_id_$id"

  /** Hands the listener its calls one by one, on a thread of the job's own. It is shut down
    * behind the call of `onDone` and refuses what comes later.
    */
  private val delivery = Executors.newSingleThreadExecutor((calls: Runnable) => new Thread(calls, s"$name-delivery"))
  /** keeps a report from getting behind the end of the job */
  private val lock = new Object

  /** The state of the job is that of this task of the JDK: not started, running, returned or
    * cancelled. A cancel and the end of the task are told apart there, in one step, so the answer
    * of `cancel` and the outcome of the job agree. A task that is cancelled before it has started
    * is never run, and the thread of a running one is interrupted.
    */
  private val future = new FutureTask[R](task)

  private[server] def start(): Unit =
    try {
      task.setSink(report)
      engine.pool.execute(() => runAndEnd())
    } catch {
      case e: Throwable =>
        // e.g. the pool has been shut down. The job is not handed out:
        engine.release(this)
        throw e
    }

  /** Runs the task, unless the job was cancelled before it started, and reports the end of the
    * job. Called exactly once for a job that was handed out, on a thread of the job pool. So a
    * job that is cancelled before its task got a thread ends when a thread of the pool gets to it.
    */
  private def runAndEnd(): Unit = {
    future.run()
    // After a cancel the interrupt flag of this thread can still be set. No interrupt follows once
    // `run` has returned. The JDK's pool clears the flag before its next task; a pool of another
    // kind would take it along.
    if (future.isCancelled) Thread.interrupted()
    val outcome: JobOutcome[R] =
      if (future.isCancelled) JobOutcome.Cancelled
      else try JobOutcome.Completed(future.get()) catch { case e: ExecutionException => JobOutcome.Failed(e.getCause) }
    engine.release(this)
    lock.synchronized {
      delivery.execute(() => calling("onDone")(listener.onDone(outcome)))
      delivery.shutdown()
    }
  }

  /** Called by the task, from any of its threads. Never waits for the listener. Throws once the
    * end of the job is reported.
    */
  private def report(msg: Envelope): Unit = {
    lock.synchronized {
      delivery.execute(() => calling("onMessage")(listener.onMessage(engine.unpack(msg))))
    }
    // a cancelled job that does not look at its interrupt flag stops at its next report
    if (Thread.interrupted()) throw new InterruptedException()
  }

  /** Nothing can make a task return: until it does, a cancelled job is not over and keeps its
    * thread of the job pool.
    */
  override def cancel(): Boolean = future.cancel(true)

  private def calling(what: String)(call: => Unit): Unit =
    try call catch {
      case e @ (NonFatal(_) | _: InterruptedException | _: ControlThrowable) =>
        engine.logError(s"The listener of $name threw in $what.", e)
      case fatal: Throwable =>
        // a server that ran on could keep a half-processed result
        try engine.logError(s"The listener of $name failed fatally in $what; the JVM is halted.", fatal)
        finally Runtime.getRuntime.halt(255)
    }
}

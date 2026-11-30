// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import java.util.concurrent.CancellationException

import viper.silver.reporter.Message

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success}

/** How the task of a job ended. It says nothing about a verdict: verification errors, parse errors
  * and a backend that crashed are reported as messages.
  */
sealed trait JobOutcome[+R]

object JobOutcome {
  /** the task returned `result` */
  final case class Completed[+R](result: R) extends JobOutcome[R]

  /** The job was cancelled before its task had returned, whatever the task then returned or threw.
    * A job that was cancelled in its last moments may have reported everything nevertheless.
    */
  case object Cancelled extends JobOutcome[Nothing]

  /** the task threw `cause`, or the job could not be started */
  final case class Failed(cause: Throwable) extends JobOutcome[Nothing]
}

/** Receives everything one job reports. All calls come from one thread that belongs to the job,
  * in the order in which the job reported, and never from a thread of the job itself or from the
  * thread that submitted it. `onDone` is the last call and happens exactly once, whatever happened
  * to the job. A job starts when it is submitted, so the first call can come before the submitting
  * call has returned.
  *
  * A listener that throws is logged and still gets the calls that follow.
  */
trait JobListener[-R] {
  def onMessage(msg: Message): Unit
  def onDone(outcome: JobOutcome[R]): Unit
}

/** A job that a [[ViperCoreServer]] has accepted. */
abstract class Job[R] private[core] () {

  /** a number for log lines; the server never finds a job by it */
  def id: Int

  /** Completes when the job's task has returned, the backend's teardown included, and the job no
    * longer counts towards the server's limit. The listener may still be behind.
    */
  def finished: Future[JobOutcome[R]]

  /** completes when the listener has received everything, `onDone` included; same outcome as `finished` */
  def done: Future[JobOutcome[R]]

  /** Cancels the job and returns without waiting for it: a job that has not started will never
    * start, and the thread of a running one is interrupted. Returns true iff this call cancelled
    * the job; its outcome is then `Cancelled`.
    */
  def cancel(): Boolean
}

/** what the future of `Job.programOf` fails with when the job was cancelled */
final class JobCancelledException extends CancellationException("the job was cancelled")

object Job {

  /** The result of `job` as the input of a job that is submitted before this result exists. A job
    * that waits for this future starts when `job` returned a result, ends as `Completed` without
    * having reported anything when `job` returned none, ends as `Failed` when `job` failed, and
    * ends as `Cancelled` when `job` was cancelled.
    *
    * The future completes when the task of `job` has returned (`finished`).
    */
  def programOf[P](job: Job[Option[P]]): Future[Option[P]] = programOf(job.finished)

  /** like `programOf(job)` for a moment of the caller's choice, e.g. the job's `done` */
  def programOf[P](outcome: Future[JobOutcome[Option[P]]]): Future[Option[P]] =
    outcome.transform {
      case Success(JobOutcome.Completed(result)) => Success(result)
      case Success(JobOutcome.Cancelled) => Failure(new JobCancelledException)
      case Success(JobOutcome.Failed(cause)) => Failure(cause)
      case Failure(cause) => Failure(cause)
    }(ExecutionContext.parasitic)
}

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import viper.silver.reporter.Message

import scala.concurrent.Future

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

/** Receives everything one job reports. All calls come from one thread, which the job has for
  * this alone, in the order in which the job reported: never from a thread that runs the job's
  * task, and never from the thread that submitted it. `onDone` is the last call and happens exactly once, whatever happened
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

  /** Completes when the job's task has returned, the backend's teardown included, or will never
    * run. The job no longer counts towards the server's limit then. Its listener may still be
    * behind; it learns of the end from `onDone`.
    */
  private[core] def returned: Future[JobOutcome[R]]

  /** Cancels the job and returns without waiting for it: a job that has not started will never
    * start, and the thread of a running one is interrupted. Returns true iff this call cancelled
    * the job; its outcome is then `Cancelled`.
    */
  def cancel(): Boolean
}

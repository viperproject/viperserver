// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.frontends.lsp

import java.util.concurrent.{Executors, RejectedExecutionException, ScheduledExecutorService, TimeUnit}

import scala.concurrent.duration.FiniteDuration
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.Try

/** The timer of the LSP frontend: one thread for the whole process, however many files and servers
  * there are. The thread only keeps the time. When a delay is over it hands the work to the
  * execution context of the caller and is free again at once, so that no piece of work can make
  * another one late.
  *
  * The thread is a daemon thread and is never stopped: it ends with the process. Work that is due
  * when its execution context no longer takes any, because it has been shut down, is dropped.
  */
object LspTimer {

  private lazy val scheduler: ScheduledExecutorService = Executors.newSingleThreadScheduledExecutor(runnable => {
    val thread = new Thread(runnable, "lsp-timer")
    thread.setDaemon(true)
    thread
  })

  /** Runs `task` on `ec` once `delay` has passed. */
  def schedule(delay: FiniteDuration)(task: => Unit)(implicit ec: ExecutionContext): Unit =
    handOver(delay, () => task, _ => ())

  /** Runs `body` on `ec` once `delay` has passed. The future ends with what `body` returns or
    * throws, and it fails if `ec` no longer takes work by then. */
  def after[T](delay: FiniteDuration)(body: => T)(implicit ec: ExecutionContext): Future[T] = {
    val promise = Promise[T]()
    handOver(delay, () => promise.complete(Try(body)), refusal => promise.failure(refusal))
    promise.future
  }

  private def handOver(delay: FiniteDuration, work: Runnable, refused: RejectedExecutionException => Unit)
                      (implicit ec: ExecutionContext): Unit = {
    val whenDue: Runnable = () => try ec.execute(work) catch { case e: RejectedExecutionException => refused(e) }
    scheduler.schedule(whenDue, delay.toNanos, TimeUnit.NANOSECONDS)
    ()
  }
}

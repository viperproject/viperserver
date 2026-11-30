// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import java.util.concurrent.{CompletableFuture, TimeUnit}

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class VerificationExecutionContextTests extends AnyWordSpec with Matchers {

  "The default execution context" should {

    "not make a pool thread a daemon because a daemon thread handed it its first work" in {
      // A new thread takes over the daemon flag of the thread that creates it unless it is told
      // otherwise, and a pool creates a thread on the thread that hands it work.
      val context = new DefaultVerificationExecutionContext()
      try {
        val isDaemon = new CompletableFuture[Boolean]()
        val submitter = new Thread(() => {
          context.submit(() => { isDaemon.complete(Thread.currentThread().isDaemon); () })
          ()
        })
        submitter.setDaemon(true)
        submitter.start()
        isDaemon.get(10, TimeUnit.SECONDS) shouldBe false
      } finally {
        context.terminate()
      }
    }
  }
}

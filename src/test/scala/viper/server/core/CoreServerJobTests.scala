// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import java.io.File
import java.util.concurrent.ConcurrentLinkedQueue

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import viper.server.ViperConfig
import viper.server.core.JobOutcome.{Cancelled, Completed, Failed}
import viper.server.vsi.DefaultVerificationServerStart
import viper.silver.ast.Program
import viper.silver.reporter.{Message, OverallFailureMessage, OverallSuccessMessage}

import scala.concurrent.duration._
import scala.concurrent.{Await, Future, Promise}
import scala.jdk.CollectionConverters._
import scala.util.Try

/** The jobs that report to a listener, with the real parser and a real verifier behind them. What
  * the job engine promises is tested without backends in `JobEngineTests`.
  */
class CoreServerJobTests extends AnyWordSpec with Matchers {

  private val correctFile = "src/test/resources/viper/sum_method.vpr"
  private val failingFile = "src/test/resources/viper/verification_error.vpr"
  private val parseErrorFile = "src/test/resources/viper/parse_error.vpr"
  private val longRunningFile = "src/test/resources/viper/long_running.vpr"
  private val silicon = SiliconConfig(List("--disableCaching"))

  private val timeout: FiniteDuration = 120.seconds
  private def await[T](f: Future[T]): T = Await.result(f, timeout)

  private class Collector[R] extends JobListener[R] {
    private val received = new ConcurrentLinkedQueue[Message]()
    private val ends = new ConcurrentLinkedQueue[JobOutcome[R]]()
    private val endedPromise = Promise[JobOutcome[R]]()
    override def onMessage(msg: Message): Unit = received.add(msg)
    override def onDone(outcome: JobOutcome[R]): Unit = { ends.add(outcome); endedPromise.success(outcome) }
    def messages: List[Message] = received.asScala.toList
    def outcomes: List[JobOutcome[R]] = ends.asScala.toList
    /** how the job ended, once this listener has been told */
    def ended: Future[JobOutcome[R]] = endedPromise.future
  }

  private def withServer(test: ViperCoreServer => Unit): Unit = {
    val context = new DefaultVerificationExecutionContext()
    val logFile = File.createTempFile("viperserver_journal_", ".log")
    logFile.deleteOnExit()
    val server = new ViperCoreServer(new ViperConfig(Seq("--logFile", logFile.getAbsolutePath)))(context) with DefaultVerificationServerStart
    try {
      await(server.start())
      test(server)
    } finally {
      if (server.isRunning) Try(await(server.stop()))
      context.terminate(10000)
    }
  }

  /** submits the parse of `file` and the verification of what it yields, as a frontend does */
  private def parseAndVerify(server: ViperCoreServer, file: String, parseListener: Collector[Option[Program]],
                             listener: Collector[Unit], backend: SiliconConfig = silicon): (Job[Option[Program]], Job[Unit]) = {
    val parse = server.requestAst(file, backend, parseListener, None, None).get
    val verification = server.verify(file, backend, parse, listener, None).get
    (parse, verification)
  }

  "A ViperCoreServer whose jobs report to listeners" should {

    "parse a file and verify the program with Silicon" in withServer { server =>
      val parseListener = new Collector[Option[Program]]
      val listener = new Collector[Unit]
      parseAndVerify(server, correctFile, parseListener, listener)
      await(listener.ended) shouldBe Completed(())
      await(parseListener.ended) shouldBe a[Completed[_]]
      parseListener.outcomes.head.asInstanceOf[Completed[Option[Program]]].result should not be None
      parseListener.messages should not be empty
      listener.messages.last shouldBe an[OverallSuccessMessage]
      listener.messages.count(m => m.isInstanceOf[OverallSuccessMessage] || m.isInstanceOf[OverallFailureMessage]) shouldBe 1
      listener.outcomes shouldBe List(Completed(()))
      // neither listener got the other job's messages:
      parseListener.messages.intersect(listener.messages) shouldBe Nil
    }

    "report the errors of a program that does not verify, and complete" in withServer { server =>
      val listener = new Collector[Unit]
      parseAndVerify(server, failingFile, new Collector[Option[Program]], listener)
      await(listener.ended) shouldBe Completed(())
      listener.messages.last shouldBe an[OverallFailureMessage]
    }

    "verify a program that the caller has already" in withServer { server =>
      val parseListener = new Collector[Option[Program]]
      server.requestAst(correctFile, silicon, parseListener, None, None).get
      val program = await(parseListener.ended).asInstanceOf[Completed[Option[Program]]].result.get
      val listener = new Collector[Unit]
      server.verify(correctFile, silicon, program, listener, None).get
      await(listener.ended) shouldBe Completed(())
      listener.messages.last shouldBe an[OverallSuccessMessage]
    }

    "end the verification of a file with a syntax error without a message" in withServer { server =>
      val parseListener = new Collector[Option[Program]]
      val listener = new Collector[Unit]
      parseAndVerify(server, parseErrorFile, parseListener, listener)
      await(parseListener.ended) shouldBe Completed(None)
      await(listener.ended) shouldBe Completed(())
      parseListener.messages should not be empty
      listener.messages shouldBe Nil
    }

    "end the parse and the verification of a file that does not exist as failed" in withServer { server =>
      val listener = new Collector[Unit]
      val parseListener = new Collector[Option[Program]]
      parseAndVerify(server, "src/test/resources/viper/no_such_file.vpr", parseListener, listener)
      await(parseListener.ended) shouldBe Failed(ViperFileNotFoundException)
      await(listener.ended) shouldBe Failed(ViperFileNotFoundException)
      listener.messages shouldBe Nil
    }

    "stop a verification that is cancelled, and take the next one" in withServer { server =>
      // with `--disableCatchingExceptions` Silicon lets the interrupt through instead of reporting
      // it as a verification failure, so the cancelled verification ends without a verdict
      val backend = SiliconConfig(List("--disableCaching", "--disableCatchingExceptions"))
      val listener = new Collector[Unit]
      val parseListener = new Collector[Option[Program]]
      val (_, verification) = parseAndVerify(server, longRunningFile, parseListener, listener, backend)
      await(parseListener.ended) shouldBe a[Completed[_]]
      Thread.sleep(1500) // Silicon is at work
      assert(listener.outcomes.isEmpty, "the verification of the long-running file had ended after 1.5 s")

      verification.cancel() shouldBe true
      await(listener.ended) shouldBe Cancelled
      listener.messages.exists(m => m.isInstanceOf[OverallSuccessMessage] || m.isInstanceOf[OverallFailureMessage]) shouldBe false

      val next = new Collector[Unit]
      parseAndVerify(server, correctFile, new Collector[Option[Program]], next)
      await(next.ended) shouldBe Completed(())
      next.messages.last shouldBe an[OverallSuccessMessage]
    }
  }
}

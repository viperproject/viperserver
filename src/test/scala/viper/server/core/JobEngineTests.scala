// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.core

import akka.actor.{Actor, Props, Status}
import ch.qos.logback.classic.{Level, Logger}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.slf4j.LoggerFactory
import viper.server.ViperConfig
import viper.server.core.JobOutcome.{Cancelled, Completed, Failed}
import viper.server.vsi.{ComputingTask, DefaultVerificationServerStart, Envelope, MessageStreamingTask, ParallelReportingTask, ProbeEnvelope, RawTask, ScriptedTask, TeardownTask}
import viper.silver.reporter.{ConfigurationConfirmation, Message}

import java.io.File
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue, CountDownLatch, CyclicBarrier, RejectedExecutionException, TimeUnit}
import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.jdk.CollectionConverters._
import scala.util.Try
import scala.util.control.NonFatal

/** A `ViperCoreServer` whose jobs run the scripted tasks of `JobLifecycleTests` instead of real
  * backends. These tasks report strings.
  */
class TestJobServer(maxActiveJobs: Int = 3)(implicit context: VerificationExecutionContext)
  extends ViperCoreServer(new ViperConfig(Seq("--maximumActiveJobs", maxActiveJobs.toString, "--logFile", TestJobServer.logFile)))(context)
    with DefaultVerificationServerStart {

  override def getGlobalLogger(config: ViperConfig): Logger = TestJobServer.logger

  override def unpack(e: Envelope): Message = e match {
    case ProbeEnvelope(s) => ConfigurationConfirmation(s)
    case other => super.unpack(other)
  }

  def submitAst(task: MessageStreamingTask[Option[String]], listener: JobListener[Option[String]]): Option[Job[Option[String]]] =
    jobEngine.submit(JobKind.Ast, task, listener, freeSlotOnCancel = false)

  def submitVerification(task: MessageStreamingTask[Unit], listener: JobListener[Unit]): Option[Job[Unit]] =
    jobEngine.submit(JobKind.Verification, task, listener, freeSlotOnCancel = false)

  def submitVerificationFreeingItsSlotOnCancel(task: MessageStreamingTask[Unit], listener: JobListener[Unit]): Option[Job[Unit]] =
    jobEngine.submit(JobKind.Verification, task, listener, freeSlotOnCancel = true)

  def submitVerificationOf(input: Future[Option[String]], mkTask: String => MessageStreamingTask[Unit],
                           listener: JobListener[Unit]): Option[Job[Unit]] =
    jobEngine.submitWaiting(JobKind.Verification, input, mkTask, (), listener, freeSlotOnCancel = false)

  def countedAstJobs: Int = jobEngine.activeJobs(JobKind.Ast)
  def countedVerificationJobs: Int = jobEngine.activeJobs(JobKind.Verification)

  /** starts a verification job that has an id and a stream, and completes with what it streamed */
  def streamOfVerification(task: MessageStreamingTask[Unit]): Future[List[String]] = {
    val jid = initializeVerificationProcess(Future.successful(Some(task)), None)
    val promise = Promise[List[String]]()
    val collector = system.actorOf(Props(new TestJobServer.Collector(promise)))
    streamMessages(jid, collector, include_ast = true).get.failed.foreach(promise.tryFailure)
    promise.future
  }
}

object TestJobServer {
  private val logger: Logger = {
    val quiet = LoggerFactory.getLogger("JobEngineTests").asInstanceOf[Logger]
    quiet.setLevel(Level.OFF)
    quiet
  }

  /** Given to every server's configuration, which would otherwise create a file of its own. The
    * file is never created, because these servers do not log to a file.
    */
  private val logFile: String = new File(System.getProperty("java.io.tmpdir"), "viperserver_job_engine_tests.log").getAbsolutePath

  def text(msg: Message): String = msg match {
    case ConfigurationConfirmation(text) => text
    case other => other.toString
  }

  private class Collector(promise: Promise[List[String]]) extends Actor {
    private var received: List[String] = Nil
    override def receive: PartialFunction[Any, Unit] = {
      case m: Message => received = received :+ text(m)
      case Status.Success => promise.trySuccess(received); context.stop(self)
      case Status.Failure(cause) => promise.tryFailure(cause); context.stop(self)
    }
  }
}

/** A listener that keeps what it is told. */
class Recorder[R] extends JobListener[R] {

  private val received = new ConcurrentLinkedQueue[String]()
  val outcomes = new ConcurrentLinkedQueue[JobOutcome[R]]()
  /** the threads that called this listener */
  val callers: java.util.Set[Thread] = ConcurrentHashMap.newKeySet[Thread]()
  /** messages that came after `onDone` */
  val late = new ConcurrentLinkedQueue[String]()
  private val isFirst = new AtomicBoolean(true)

  @volatile var onFirstMessage: () => Unit = () => ()
  @volatile var onEachMessage: String => Unit = _ => ()
  @volatile var onEnd: JobOutcome[R] => Unit = _ => ()

  override def onMessage(message: Message): Unit = {
    val msg = TestJobServer.text(message)
    callers.add(Thread.currentThread())
    if (!outcomes.isEmpty) late.add(msg)
    received.add(msg)
    if (isFirst.compareAndSet(true, false)) onFirstMessage()
    onEachMessage(msg)
  }

  override def onDone(outcome: JobOutcome[R]): Unit = {
    callers.add(Thread.currentThread())
    outcomes.add(outcome)
    onEnd(outcome)
  }

  def messages: List[String] = received.asScala.toList
}

/** Tests for jobs that report to a listener, which `ViperCoreServer` runs without actors. The
  * first group has the tests of `viper.server.vsi.JobLifecycleTests` that carry over; the other
  * groups cover what only these jobs promise. `CoreServerJobTests` runs such jobs with the real
  * parser and a real verifier.
  */
class JobEngineTests extends AnyWordSpec with Matchers {

  private val timeout: FiniteDuration = 10.seconds

  private def await[T](f: Future[T]): T = Await.result(f, timeout)

  private def awaitLatch(latch: CountDownLatch): Unit =
    assert(latch.await(timeout.toMillis, TimeUnit.MILLISECONDS), "timed out waiting for latch")

  private def eventually(condition: => Boolean): Unit = {
    val deadline = timeout.fromNow
    while (!condition) {
      if (deadline.isOverdue()) fail("condition did not hold before timeout")
      Thread.sleep(10)
    }
  }

  private def withServer(maxActiveJobs: Int = 3, poolSize: Int = 4)(test: TestJobServer => Unit): Unit =
    withServerAndPool(maxActiveJobs, poolSize)((server, _) => test(server))

  private def withServerAndPool(maxActiveJobs: Int = 3, poolSize: Int)(test: (TestJobServer, VerificationExecutionContext) => Unit): Unit =
    withPool(poolSize) { context =>
      val server = new TestJobServer(maxActiveJobs)(context)
      await(server.start())
      try {
        test(server, context)
      } finally {
        if (server.isRunning) Try(await(server.stop()))
      }
    }

  private def withPool(poolSize: Int = 4)(test: VerificationExecutionContext => Unit): Unit = {
    val context = new DefaultVerificationExecutionContext(actorSystemName = "JobEngineTests", threadPoolSize = Some(poolSize))
    try {
      test(context)
    } finally {
      try {
        context.terminate(10000)
      } catch {
        case NonFatal(e) => println(s"terminating the execution context failed: $e")
      }
    }
  }

  /** runs both on threads of their own that start at the same moment, and returns what they returned or threw */
  private def atOnce[X, Y](first: => X, second: => Y): (Try[X], Try[Y]) = {
    val barrier = new CyclicBarrier(2)
    @volatile var x: Try[X] = null
    @volatile var y: Try[Y] = null
    val threads = Seq(
      new Thread(() => { barrier.await(); x = Try(first) }),
      new Thread(() => { barrier.await(); y = Try(second) }))
    threads.foreach(_.start())
    threads.foreach(_.join(timeout.toMillis))
    assert(x != null && y != null, "the two calls did not both return")
    (x, y)
  }

  /** Takes a thread of `pool` until the returned latch is counted down. When the pool has only
    * this one thread, a task that is handed to it meanwhile waits.
    */
  private def occupy(pool: VerificationExecutionContext): CountDownLatch = {
    val running = new CountDownLatch(1)
    val free = new CountDownLatch(1)
    pool.execute(() => { running.countDown(); free.await() })
    awaitLatch(running)
    free
  }

  /** an engine without a server around it, for the tests of what an engine logs */
  private def engineOn(pool: VerificationExecutionContext, logError: (String, Throwable) => Unit = (_, _) => (),
                       logWarning: String => Unit = _ => (), cancelLimit: FiniteDuration = JobEngine.defaultLimit): JobEngine =
    new JobEngine(3, runnable => pool.execute(runnable), e => ConfigurationConfirmation(e.asInstanceOf[ProbeEnvelope].s),
      logError, logWarning, cancelLimit)

  /** reports `before` and then waits until it is interrupted */
  private def blockedTask(): ScriptedTask[Unit] = new ScriptedTask[Unit](Seq("before", "after"), (), blockAfter = Some(1))

  "A job that reports to a listener" should {

    "give its listener all messages in order, then the outcome, exactly once" in withServer() { server =>
      val listener = new Recorder[Unit]
      val job = server.submitVerification(new ScriptedTask[Unit](Seq("m1", "m2", "m3"), ()), listener).get
      await(job.done) shouldBe Completed(())
      await(job.finished) shouldBe Completed(())
      listener.messages shouldBe List("m1", "m2", "m3")
      listener.outcomes.asScala.toList shouldBe List(Completed(()))
      listener.late shouldBe empty
    }

    "call its listener from one thread, which is neither the job's nor the submitter's" in withServer() { server =>
      val listener = new Recorder[Unit]
      val task = new RawTask[Unit](t => (1 to 100).foreach(i => t.say(s"m$i")))
      val job = server.submitVerification(task, listener).get
      await(job.done) shouldBe Completed(())
      listener.callers.size shouldBe 1
      listener.callers.asScala.head should not be task.thread
      listener.callers.asScala.head should not be Thread.currentThread()
    }

    "deliver more messages than the buffer of the actor-based jobs holds without losing or reordering any" in withServer() { server =>
      val messages = (1 to 25000).map(i => s"m$i")
      val listener = new Recorder[Unit]
      val job = server.submitVerification(new ScriptedTask[Unit](messages, ()), listener).get
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe messages.toList
    }

    "deliver the messages that several threads of one job report at once, keeping each thread's order" in withServer() { server =>
      val threads = 4
      val perThread = 2000
      val task = new ParallelReportingTask(threads, perThread)
      val listener = new Recorder[Unit]
      await(server.submitVerification(task, listener).get.done) shouldBe Completed(())
      task.failures shouldBe empty
      val received = listener.messages
      received.size shouldBe threads * perThread
      (0 until threads).foreach(t =>
        received.filter(_.startsWith(s"t$t-")) shouldBe (0 until perThread).map(i => s"t$t-$i").toList)
    }

    "not be held up by a listener that does not return" in withServer() { server =>
      val messages = (1 to 25000).map(i => s"m$i")
      val task = new ScriptedTask[Unit](messages, ())
      val listener = new Recorder[Unit]
      val listenerIsStuck = new CountDownLatch(1)
      val listenerMayContinue = new CountDownLatch(1)
      listener.onFirstMessage = () => {
        listenerIsStuck.countDown()
        listenerMayContinue.await()
      }
      val job = server.submitVerification(task, listener).get
      try {
        awaitLatch(listenerIsStuck)
        // the task reports everything and returns while its listener is stuck at the first message:
        await(job.finished) shouldBe Completed(())
        assert(!job.done.isCompleted, "the job was done although its listener had not received everything")
        server.countedVerificationJobs shouldBe 0
      } finally {
        listenerMayContinue.countDown()
      }
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe messages.toList
    }

    "give the listener of an AST job its messages and its result" in withServer() { server =>
      val listener = new Recorder[Option[String]]
      val job = server.submitAst(new ScriptedTask[Option[String]](Seq("a1", "a2"), Some("program")), listener).get
      await(job.done) shouldBe Completed(Some("program"))
      listener.messages shouldBe List("a1", "a2")
    }

    "be refused at capacity, and be admitted again as soon as an earlier job has finished" in withServer(maxActiveJobs = 2) { server =>
      val blocked = (1 to 2).map(i => new ScriptedTask[Unit](Seq(s"m$i"), (), blockAfter = Some(1)))
      val listeners = blocked.map(_ => new Recorder[Unit])
      val jobs = blocked.zip(listeners).map { case (task, listener) => server.submitVerification(task, listener).get }
      val refused = new Recorder[Unit]
      server.submitVerification(new ScriptedTask[Unit](Seq("rejected"), ()), refused) shouldBe None
      // AST jobs are counted on their own:
      val ast = server.submitAst(new ScriptedTask[Option[String]](Nil, None), new Recorder[Option[String]])
      ast should not be None

      blocked.foreach(_.release.countDown())
      jobs.foreach(job => await(job.finished) shouldBe Completed(()))
      // no waiting: the slot is free before `finished` completes
      val listener = new Recorder[Unit]
      val job = server.submitVerification(new ScriptedTask[Unit](Seq("admitted"), ()), listener).get
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe List("admitted")
      jobs.foreach(job => await(job.done))
      listeners.map(_.messages) shouldBe List(List("m1"), List("m2"))
      refused.outcomes shouldBe empty
    }

    "be interrupted by `cancel`, end as cancelled, and free its slot" in withServer() { server =>
      val task = blockedTask()
      val listener = new Recorder[Unit]
      val job = server.submitVerification(task, listener).get
      awaitLatch(task.started)

      job.cancel() shouldBe true
      await(job.done) shouldBe Cancelled
      await(job.finished) shouldBe Cancelled
      listener.messages shouldBe List("before")
      listener.outcomes.asScala.toList shouldBe List(Cancelled)
      assert(task.wasInterrupted)
      server.countedVerificationJobs shouldBe 0
    }

    "stop at its next report when it only computes and reports and is cancelled" in withServer() { server =>
      val maxReports = 1000000 // several minutes of work
      val task = new ComputingTask(maxReports)
      val listener = new Recorder[Unit]
      val job = server.submitVerification(task, listener).get
      eventually(task.reports >= 10)

      job.cancel() shouldBe true
      awaitLatch(task.finished)
      assert(task.wasInterrupted)
      assert(task.reports < maxReports)
      await(job.done) shouldBe Cancelled
      // the report that noticed the cancel got its message through, and none came after it:
      val received = listener.messages
      received shouldBe (0 until received.size).map(i => s"r$i").toList
      received.size shouldBe task.reports + 1
    }

    "answer `cancel` before its teardown has finished, and end and free its slot only after it" in withServer(maxActiveJobs = 1) { server =>
      val task = new TeardownTask
      val listener = new Recorder[Unit]
      val job = server.submitVerification(task, listener).get
      awaitLatch(task.started)
      try {
        job.cancel() shouldBe true
        awaitLatch(task.teardownStarted)
        Thread.sleep(300)
        assert(!job.finished.isCompleted, "the job had finished although its teardown was still running")
        assert(!job.done.isCompleted)
        listener.outcomes shouldBe empty
        server.countedVerificationJobs shouldBe 1
        server.submitVerification(new ScriptedTask[Unit](Seq("rejected"), ()), new Recorder[Unit]) shouldBe None
      } finally {
        task.releaseTeardown.countDown()
      }
      await(job.finished) shouldBe Cancelled
      val next = server.submitVerification(new ScriptedTask[Unit](Seq("admitted"), ()), new Recorder[Unit])
      next should not be None
      await(job.done) shouldBe Cancelled
      listener.messages shouldBe List("before")
    }

    "end as cancelled when it is cancelled before its task got a thread, and never run that task" in withServerAndPool(poolSize = 1) { (server, pool) =>
      val free = occupy(pool)
      val task = new ScriptedTask[Unit](Seq("never reported"), ())
      try {
        val listener = new Recorder[Unit]
        // the task is handed to the pool, which has no thread for it:
        val job = server.submitVerification(task, listener).get

        job.cancel() shouldBe true
        await(job.done) shouldBe Cancelled
        listener.messages shouldBe Nil
        listener.outcomes.asScala.toList shouldBe List(Cancelled)
        server.countedVerificationJobs shouldBe 0
      } finally {
        free.countDown() // only now the pool gets to the task
      }
      assert(!task.started.await(500, TimeUnit.MILLISECONDS), "the task ran although its job had been cancelled")
    }

    "not be cancelled by `cancel` once it has ended, or a second time" in withServer() { server =>
      val ended = server.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), new Recorder[Unit]).get
      await(ended.done) shouldBe Completed(())
      ended.cancel() shouldBe false

      val task = blockedTask()
      val running = server.submitVerification(task, new Recorder[Unit]).get
      awaitLatch(task.started)
      running.cancel() shouldBe true
      running.cancel() shouldBe false
      await(running.done) shouldBe Cancelled
      running.cancel() shouldBe false
    }

    "be interrupted by `cancel` when it is an AST job" in withServer() { server =>
      val task = new ScriptedTask[Option[String]](Seq("a1", "a2"), Some("program"), blockAfter = Some(1))
      val listener = new Recorder[Option[String]]
      val job = server.submitAst(task, listener).get
      awaitLatch(task.started)

      job.cancel() shouldBe true
      await(job.done) shouldBe Cancelled
      listener.messages shouldBe List("a1")
      assert(task.wasInterrupted)
    }

    "be cancelled when the server is stopped" in withServer() { server =>
      val verTask = new ScriptedTask[Unit](Seq("v1", "v2"), (), blockAfter = Some(1))
      val astTask = new ScriptedTask[Option[String]](Seq("a1", "a2"), Some("program"), blockAfter = Some(1))
      val verListener = new Recorder[Unit]
      val astListener = new Recorder[Option[String]]
      val ver = server.submitVerification(verTask, verListener).get
      val ast = server.submitAst(astTask, astListener).get
      awaitLatch(verTask.started)
      awaitLatch(astTask.started)

      await(server.stop()) shouldBe Nil
      assert(!server.isRunning)
      // the tasks had returned when the future of `stop` completed:
      assert(ver.finished.isCompleted && ast.finished.isCompleted)
      await(ver.done) shouldBe Cancelled
      await(ast.done) shouldBe Cancelled
      verListener.messages shouldBe List("v1")
      astListener.messages shouldBe List("a1")
      assert(verTask.wasInterrupted)
      assert(astTask.wasInterrupted)
    }

    "be refused with an exception after the server has been stopped" in withServer() { server =>
      await(server.stop())
      val listener = new Recorder[Unit]
      an[IllegalStateException] should be thrownBy server.submitVerification(new ScriptedTask[Unit](Nil, ()), listener)
      an[IllegalStateException] should be thrownBy server.submitAst(new ScriptedTask[Option[String]](Nil, None), new Recorder[Option[String]])
      an[IllegalStateException] should be thrownBy server.submitVerificationOf(Future.successful(Some("program")), _ => new ScriptedTask[Unit](Nil, ()), listener)
      listener.outcomes shouldBe empty
    }

    "not get the interrupt that was meant for the job before it on the same thread" in withServer(poolSize = 1) { server =>
      // like a backend's teardown, this task returns with the interrupt flag of its thread set:
      val first = new RawTask[Unit](t => {
        t.say("first")
        try new CountDownLatch(1).await() catch { case _: InterruptedException => Thread.currentThread().interrupt() }
      })
      val firstJob = server.submitVerification(first, new Recorder[Unit]).get
      awaitLatch(first.started)
      firstJob.cancel() shouldBe true
      await(firstJob.done) shouldBe Cancelled

      @volatile var flagAtStart = true
      val second = new RawTask[Unit](t => {
        flagAtStart = Thread.currentThread().isInterrupted
        Thread.sleep(50)
        t.say("second")
      })
      val listener = new Recorder[Unit]
      await(server.submitVerification(second, listener).get.done) shouldBe Completed(())
      second.thread shouldBe first.thread
      flagAtStart shouldBe false
      listener.messages shouldBe List("second")
    }

    "not leave the interrupt of its cancel to what reacts to its end on the same thread" in withServer() { server =>
      // like a backend's teardown, this task returns with the interrupt flag of its thread set:
      val task = new RawTask[Unit](_ =>
        try new CountDownLatch(1).await() catch { case _: InterruptedException => Thread.currentThread().interrupt() })
      val job = server.submitVerification(task, new Recorder[Unit]).get
      val reaction = Promise[(Thread, Boolean)]()
      // runs on the thread that completes `finished`, which is the job's:
      job.finished.onComplete(_ =>
        reaction.success((Thread.currentThread(), Thread.currentThread().isInterrupted))
      )(ExecutionContext.parasitic)
      awaitLatch(task.started)
      job.cancel() shouldBe true
      val (thread, interrupted) = await(reaction.future)
      thread shouldBe task.thread
      interrupted shouldBe false
      await(job.done) shouldBe Cancelled
    }

    "refuse a report that comes after its task has registered its end, as a job with a stream does" in withServer() { server =>
      val task = new RawTask[Option[String]](t => {
        t.say("m1")
        t.end(success = true)
        val late = Try(t.say("late")).failed.map(_.getClass.getSimpleName).getOrElse("accepted")
        val secondEnd = Try(t.end(success = true)).failed.map(_.getClass.getSimpleName).getOrElse("accepted")
        Some(s"$late, $secondEnd")
      })
      val listener = new Recorder[Option[String]]
      await(server.submitAst(task, listener).get.done) shouldBe Completed(Some("IllegalStateException, IllegalStateException"))
      listener.messages shouldBe List("m1")
    }
  }

  "A job that reports to a listener, unlike a job with a stream," should {

    "start when it is submitted" in withServer() { server =>
      val task = blockedTask()
      val job = server.submitVerification(task, new Recorder[Unit]).get
      awaitLatch(task.started)
      job.cancel()
    }

    "free its slot when it ends, also when it is an AST job" in withServer(maxActiveJobs = 1) { server =>
      val first = server.submitAst(new ScriptedTask[Option[String]](Seq("a1"), Some("program")), new Recorder[Option[String]]).get
      await(first.finished) shouldBe Completed(Some("program"))
      server.countedAstJobs shouldBe 0
      val second = server.submitAst(new ScriptedTask[Option[String]](Seq("a2"), Some("program")), new Recorder[Option[String]])
      second should not be None
      await(second.get.done) shouldBe Completed(Some("program"))
    }
  }

  "A verification that is submitted before its program exists" should {

    "run on the program of the AST job once that is there" in withServer() { server =>
      val astTask = new ScriptedTask[Option[String]](Seq("a1"), Some("program"), blockAfter = Some(1))
      val ast = server.submitAst(astTask, new Recorder[Option[String]]).get
      @volatile var receivedAst: Option[String] = None
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Job.programOf(ast), program => {
        receivedAst = Some(program)
        new ScriptedTask[Unit](Seq("v1"), ())
      }, listener).get
      server.countedVerificationJobs shouldBe 1
      Thread.sleep(200)
      assert(!ver.finished.isCompleted && receivedAst.isEmpty)

      astTask.release.countDown()
      await(ver.done) shouldBe Completed(())
      receivedAst shouldBe Some("program")
      // only its own messages:
      listener.messages shouldBe List("v1")
    }

    "take no thread of the job pool while it waits" in withServer(poolSize = 1) { server =>
      val waiting = server.submitVerificationOf(Promise[Option[String]]().future, _ => new ScriptedTask[Unit](Seq("v1"), ()), new Recorder[Unit]).get
      // the pool's only thread is free for another job:
      val listener = new Recorder[Unit]
      await(server.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), listener).get.done) shouldBe Completed(())
      listener.messages shouldBe List("m1")
      assert(!waiting.finished.isCompleted)
      waiting.cancel() shouldBe true
    }

    "run at once when the program is already there" in withServer() { server =>
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Future.successful(Some("program")), _ => new ScriptedTask[Unit](Seq("v1"), ()), listener).get
      await(ver.done) shouldBe Completed(())
      listener.messages shouldBe List("v1")
    }

    "end without messages when the AST job produced no program" in withServer() { server =>
      val ast = server.submitAst(new ScriptedTask[Option[String]](Seq("parse error"), None), new Recorder[Option[String]]).get
      @volatile var taskCreated = false
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Job.programOf(ast), _ => {
        taskCreated = true
        new ScriptedTask[Unit](Seq("v1"), ())
      }, listener).get
      await(ver.done) shouldBe Completed(())
      listener.messages shouldBe Nil
      assert(!taskCreated)
      server.countedVerificationJobs shouldBe 0
    }

    "end as failed when the AST job threw" in withServer() { server =>
      val crash = new IllegalStateException("the parser crashed")
      val ast = server.submitAst(new RawTask[Option[String]](_ => throw crash), new Recorder[Option[String]]).get
      @volatile var taskCreated = false
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Job.programOf(ast), _ => {
        taskCreated = true
        new ScriptedTask[Unit](Seq("v1"), ())
      }, listener).get
      await(ast.done) shouldBe Failed(crash)
      await(ver.done) shouldBe Failed(crash)
      listener.messages shouldBe Nil
      assert(!taskCreated)
      server.countedVerificationJobs shouldBe 0
    }

    "end as cancelled when the AST job is cancelled" in withServer() { server =>
      val astTask = new ScriptedTask[Option[String]](Seq("a1"), Some("program"), blockAfter = Some(1))
      val ast = server.submitAst(astTask, new Recorder[Option[String]]).get
      @volatile var taskCreated = false
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Job.programOf(ast), _ => {
        taskCreated = true
        new ScriptedTask[Unit](Seq("v1"), ())
      }, listener).get
      awaitLatch(astTask.started)

      ast.cancel() shouldBe true
      await(ast.done) shouldBe Cancelled
      await(ver.done) shouldBe Cancelled
      listener.messages shouldBe Nil
      listener.outcomes.asScala.toList shouldBe List(Cancelled)
      assert(!taskCreated)
      ver.cancel() shouldBe false
      server.countedVerificationJobs shouldBe 0
    }

    "end as cancelled at once when it is cancelled itself, and ignore the program that comes later" in withServer() { server =>
      val program = Promise[Option[String]]()
      @volatile var taskCreated = false
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(program.future, _ => {
        taskCreated = true
        new ScriptedTask[Unit](Seq("v1"), ())
      }, listener).get
      server.countedVerificationJobs shouldBe 1

      ver.cancel() shouldBe true
      await(ver.done) shouldBe Cancelled
      server.countedVerificationJobs shouldBe 0
      program.success(Some("program"))
      Thread.sleep(200)
      assert(!taskCreated)
      listener.outcomes.asScala.toList shouldBe List(Cancelled)
    }

    "end as cancelled when it is still waiting as the server is stopped" in withServer() { server =>
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(Promise[Option[String]]().future, _ => new ScriptedTask[Unit](Seq("v1"), ()), listener).get
      await(server.stop()) shouldBe Nil
      await(ver.done) shouldBe Cancelled
    }

    "end as failed when the thread pool refuses its task as the program arrives" in withPool() { context =>
      val server = new TestJobServer(3)(context)
      await(server.start())
      val program = Promise[Option[String]]()
      val listener = new Recorder[Unit]
      val ver = server.submitVerificationOf(program.future, _ => new ScriptedTask[Unit](Seq("v1"), ()), listener).get
      context.executorService.shutdown()
      program.success(Some("program"))
      val outcome = await(ver.done)
      outcome shouldBe a[Failed]
      outcome.asInstanceOf[Failed].cause shouldBe a[RejectedExecutionException]
      listener.messages shouldBe Nil
      server.countedVerificationJobs shouldBe 0
    }
  }

  "The slots of jobs that report to a listener" should {

    "go to exactly one of two submissions that are made for the last one at the same moment" in withServer(maxActiveJobs = 1) { server =>
      (1 to 100).foreach { _ =>
        val tasks = Seq(blockedTask(), blockedTask())
        val (a, b) = atOnce(
          server.submitVerification(tasks(0), new Recorder[Unit]),
          server.submitVerification(tasks(1), new Recorder[Unit]))
        val admitted = Seq(a.get, b.get).flatten
        admitted.size shouldBe 1
        server.countedVerificationJobs shouldBe 1
        tasks.foreach(_.release.countDown())
        await(admitted.head.finished)
        server.countedVerificationJobs shouldBe 0
      }
    }

    "be free for a submission that the listener makes when it is told the end" in withServer(maxActiveJobs = 1) { server =>
      val listener = new Recorder[Unit]
      val next = Promise[Option[Job[Unit]]]()
      listener.onEnd = _ => next.complete(Try(server.submitVerification(new ScriptedTask[Unit](Seq("next"), ()), new Recorder[Unit])))
      server.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), listener).get
      val admitted = await(next.future)
      admitted should not be None
      await(admitted.get.done) shouldBe Completed(())
    }

    "be free for a submission that is made the moment `finished` completes" in withServer(maxActiveJobs = 1) { server =>
      val task = new ScriptedTask[Unit](Seq("m1"), (), blockAfter = Some(1))
      val job = server.submitVerification(task, new Recorder[Unit]).get
      val next = Promise[Option[Job[Unit]]]()
      // runs on the thread that completes `finished`:
      job.finished.onComplete(_ =>
        next.complete(Try(server.submitVerification(new ScriptedTask[Unit](Seq("next"), ()), new Recorder[Unit])))
      )(ExecutionContext.parasitic)
      task.release.countDown()
      val admitted = await(next.future)
      admitted should not be None
      await(admitted.get.done) shouldBe Completed(())
    }

    "be given up at the cancel when the submitter asked for that, and not a second time when the task returns" in withServer(maxActiveJobs = 1) { server =>
      val task = new TeardownTask
      val job = server.submitVerificationFreeingItsSlotOnCancel(task, new Recorder[Unit]).get
      awaitLatch(task.started)
      val nextTask = blockedTask()
      try {
        job.cancel() shouldBe true
        awaitLatch(task.teardownStarted)
        server.countedVerificationJobs shouldBe 0
        // admitted while the cancelled job is still tearing down:
        val next = server.submitVerification(nextTask, new Recorder[Unit])
        next should not be None
        awaitLatch(nextTask.started)
        server.countedVerificationJobs shouldBe 1
        assert(!job.finished.isCompleted)

        task.releaseTeardown.countDown()
        await(job.done) shouldBe Cancelled
        server.countedVerificationJobs shouldBe 1
        nextTask.release.countDown()
        await(next.get.finished) shouldBe Completed(())
        server.countedVerificationJobs shouldBe 0
      } finally {
        task.releaseTeardown.countDown()
        nextTask.release.countDown()
      }
    }
  }

  "The end of a job" should {

    "be reported when its task throws" in withServer() { server =>
      val crash = new IllegalArgumentException("the task crashed")
      val listener = new Recorder[Unit]
      val job = server.submitVerification(new RawTask[Unit](t => { t.say("m1"); throw crash }), listener).get
      await(job.done) shouldBe Failed(crash)
      listener.messages shouldBe List("m1")
      listener.outcomes.asScala.toList shouldBe List(Failed(crash))
      server.countedVerificationJobs shouldBe 0
    }

    "be reported when its task throws from its own error handling" in withServer() { server =>
      val listener = new Recorder[Unit]
      val task = new RawTask[Unit](t => {
        try throw new IllegalArgumentException("the task crashed") catch {
          case _: IllegalArgumentException =>
            t.end(success = false)
            t.end(success = false) // throws
        }
      })
      val outcome = await(server.submitVerification(task, listener).get.done)
      outcome shouldBe a[Failed]
      outcome.asInstanceOf[Failed].cause shouldBe an[IllegalStateException]
      listener.outcomes.size shouldBe 1
      server.countedVerificationJobs shouldBe 0
    }

    "be reported when its task throws an `Error`" in withServer() { server =>
      Seq(new AssertionError("thrown by a test"), new LinkageError("thrown by a test")).foreach { error =>
        val listener = new Recorder[Unit]
        val job = server.submitVerification(new RawTask[Unit](_ => throw error), listener).get
        await(job.done) shouldBe Failed(error)
        listener.outcomes.asScala.toList shouldBe List(Failed(error))
      }
      server.countedVerificationJobs shouldBe 0
      // the pool's thread is still usable:
      await(server.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), new Recorder[Unit]).get.done) shouldBe Completed(())
    }

    "be reported when its task returns with the interrupt flag of its thread set" in withServer(poolSize = 1) { server =>
      val listener = new Recorder[Unit]
      val task = new RawTask[Unit](t => { t.say("m1"); Thread.currentThread().interrupt() })
      val job = server.submitVerification(task, listener).get
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe List("m1")

      @volatile var flagAtStart = true
      val next = new RawTask[Unit](_ => flagAtStart = Thread.currentThread().isInterrupted)
      await(server.submitVerification(next, new Recorder[Unit]).get.done) shouldBe Completed(())
      next.thread shouldBe task.thread
      flagAtStart shouldBe false
    }

    "come after every report that was accepted, when a thread of the job still reports as its task returns" in withServer() { server =>
      (1 to 30).foreach { _ =>
        val accepted = new AtomicInteger(0)
        val refusal = Promise[Throwable]()
        val task = new RawTask[Unit](t => {
          val reporter = new Thread(() => {
            try {
              while (true) {
                t.say(s"x${accepted.get()}")
                accepted.incrementAndGet()
              }
            } catch {
              case e: Throwable => refusal.success(e)
            }
          })
          reporter.start()
          while (accepted.get() < 100) Thread.onSpinWait()
        })
        val listener = new Recorder[Unit]
        val job = server.submitVerification(task, listener).get
        await(job.done) shouldBe Completed(())
        await(refusal.future) shouldBe an[IllegalStateException]
        listener.late shouldBe empty
        listener.messages shouldBe (0 until accepted.get()).map(i => s"x$i").toList
      }
    }
  }

  "`cancel`" should {

    "agree with the outcome, and free the slot exactly once, when it comes as the task returns" in withServer() { server =>
      val random = new java.util.Random(1)
      var cancelledRuns = 0
      (1 to 400).foreach { i =>
        val task = new RawTask[Unit](t => t.say("m"))
        val listener = new Recorder[Unit]
        val job =
          if (i % 2 == 0) server.submitVerification(task, listener).get
          else server.submitVerificationFreeingItsSlotOnCancel(task, listener).get
        val spinUntil = System.nanoTime() + random.nextInt(150000)
        while (System.nanoTime() < spinUntil) Thread.onSpinWait()
        val cancelled = job.cancel()
        val outcome = await(job.done)
        if (cancelled) cancelledRuns += 1
        withClue(s"run $i: `cancel` returned $cancelled and the outcome was $outcome. ") {
          (outcome == Cancelled) shouldBe cancelled
          if (!cancelled) outcome shouldBe Completed(())
          await(job.finished) shouldBe outcome
          listener.outcomes.asScala.toList shouldBe List(outcome)
          server.countedVerificationJobs shouldBe 0
        }
      }
      // both orders occurred, or the test showed nothing:
      withClue(s"$cancelledRuns of 400 runs were cancelled. ") {
        cancelledRuns should (be > 0 and be < 400)
      }
    }
  }

  "A cancelled job whose task does not return" should {

    "be logged once when the limit has passed, and a cancelled job whose task returns in time not at all" in withPool() { context =>
      val warnings = new ConcurrentLinkedQueue[String]()
      val engine = engineOn(context, logWarning = what => warnings.add(what), cancelLimit = 300.millis)
      val stuck = new TeardownTask
      val prompt = blockedTask()
      val stuckJob = engine.submit(JobKind.Verification, stuck, new Recorder[Unit], freeSlotOnCancel = false).get
      val promptJob = engine.submit(JobKind.Verification, prompt, new Recorder[Unit], freeSlotOnCancel = false).get
      awaitLatch(stuck.started)
      awaitLatch(prompt.started)
      try {
        stuckJob.cancel() shouldBe true
        promptJob.cancel() shouldBe true
        warnings shouldBe empty
        await(promptJob.done) shouldBe Cancelled
        eventually(!warnings.isEmpty)
        Thread.sleep(500)
        warnings.asScala.toList shouldBe
          List("ver_id_0 was cancelled 300 milliseconds ago and its task has not returned. It keeps its thread of the job pool until it does.")
        // the job is not over:
        assert(!stuckJob.finished.isCompleted)
        engine.activeJobs(JobKind.Verification) shouldBe 1
      } finally {
        stuck.releaseTeardown.countDown()
      }
      await(stuckJob.done) shouldBe Cancelled
      await(engine.stop(JobEngine.defaultLimit)) shouldBe Nil
    }
  }

  "A listener" should {

    "get the messages and the end that follow when it throws, which is logged" in withPool() { context =>
      val failures = new ConcurrentLinkedQueue[Throwable]()
      val engine = engineOn(context, logError = (_, cause) => failures.add(cause))
      val listener = new Recorder[Unit]
      listener.onEachMessage = {
        case "m1" => throw new IllegalArgumentException("thrown by a test")
        case "m2" => throw new NotImplementedError("thrown by a test")
        case "m3" => throw new AssertionError("thrown by a test")
        case _ =>
      }
      listener.onEnd = _ => throw new IllegalArgumentException("thrown by a test")
      val job = engine.submit(JobKind.Verification, new ScriptedTask[Unit](Seq("m1", "m2", "m3", "m4"), ()), listener, freeSlotOnCancel = false).get
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe List("m1", "m2", "m3", "m4")
      listener.outcomes.asScala.toList shouldBe List(Completed(()))
      failures.asScala.toList.map(_.getClass.getSimpleName) shouldBe
        List("IllegalArgumentException", "NotImplementedError", "AssertionError", "IllegalArgumentException")
    }

    "get the messages and the end that follow when it returns with the interrupt flag of its thread set" in withServer() { server =>
      val listener = new Recorder[Unit]
      listener.onEachMessage = _ => Thread.currentThread().interrupt()
      val job = server.submitVerification(new ScriptedTask[Unit](Seq("m1", "m2", "m3"), ()), listener).get
      await(job.done) shouldBe Completed(())
      listener.messages shouldBe List("m1", "m2", "m3")
      listener.outcomes.asScala.toList shouldBe List(Completed(()))
    }

    "end the JVM with exit code 255 when it fails fatally" in {
      val java = new File(new File(System.getProperty("java.home"), "bin"), "java").getPath
      val builder = new ProcessBuilder(java, "viper.server.core.FatalListenerMain")
      // through the environment: under sbt the class path is longer than a command line may be on Windows
      builder.environment().put("CLASSPATH", System.getProperty("java.class.path"))
      builder.redirectErrorStream(true)
      builder.redirectOutput(ProcessBuilder.Redirect.DISCARD)
      val process = builder.start()
      try {
        assert(process.waitFor(120, TimeUnit.SECONDS), "the JVM with the failing listener did not end")
        process.exitValue() shouldBe 255
      } finally {
        process.destroyForcibly()
      }
    }
  }

  "`stop`" should {

    "either refuse a submission that is made at the same moment or cancel its job" in withPool() { context =>
      val tasks = (1 to 30).map { _ =>
        val server = new TestJobServer(3)(context)
        await(server.start())
        val engine = server.jobEngine
        val task = blockedTask()
        val (submitted, stopped) = atOnce(server.submitVerification(task, new Recorder[Unit]), server.stop())
        await(stopped.get) shouldBe Nil
        if (submitted.isFailure) {
          submitted.failed.get shouldBe an[IllegalStateException]
        } else {
          await(submitted.get.get.done) shouldBe Cancelled
        }
        engine.activeJobs(JobKind.Verification) shouldBe 0
        task
      }
      // a task either never started, or it was running and the cancel interrupted it:
      Thread.sleep(200)
      withClue("tasks that ran although their jobs had been cancelled before they started: ") {
        tasks.count(task => task.started.getCount == 0 && !task.wasInterrupted) shouldBe 0
      }
    }

    "refuse a submission that had passed the server's check when `stop` came" in withServer() { server =>
      // what such a submission holds:
      val engine = server.jobEngine
      await(server.stop())
      val listener = new Recorder[Unit]
      an[IllegalStateException] should be thrownBy
        engine.submit(JobKind.Verification, new ScriptedTask[Unit](Seq("m1"), ()), listener, freeSlotOnCancel = false)
      an[IllegalStateException] should be thrownBy
        engine.submitWaiting(JobKind.Verification, Future.successful(Some("program")), (_: String) => new ScriptedTask[Unit](Nil, ()), (), listener, freeSlotOnCancel = false)
      engine.activeJobs(JobKind.Verification) shouldBe 0
      Thread.sleep(100)
      listener.messages shouldBe Nil
      listener.outcomes shouldBe empty
    }

    "not get in the way of a `cancel` that is made at the same moment" in withPool() { context =>
      (1 to 30).foreach { _ =>
        val server = new TestJobServer(3)(context)
        await(server.start())
        val task = blockedTask()
        val job = server.submitVerification(task, new Recorder[Unit]).get
        awaitLatch(task.started)
        val engine = server.jobEngine
        val (_, stopped) = atOnce(job.cancel(), server.stop())
        await(stopped.get) shouldBe Nil
        await(job.done) shouldBe Cancelled
        engine.activeJobs(JobKind.Verification) shouldBe 0
      }
    }

    "end a waiting verification and its AST job, which has not started, as cancelled" in withServerAndPool(poolSize = 1) { (server, pool) =>
      val free = occupy(pool)
      val astTask = new ScriptedTask[Option[String]](Seq("a1"), Some("program"))
      val stopped = try {
        // the pool has no thread for the task of the AST job:
        val ast = server.submitAst(astTask, new Recorder[Option[String]]).get
        val ver = server.submitVerificationOf(Job.programOf(ast), _ => new ScriptedTask[Unit](Seq("v1"), ()), new Recorder[Unit]).get

        val stopped = server.stop()
        await(ast.done) shouldBe Cancelled
        await(ver.done) shouldBe Cancelled
        stopped
      } finally {
        free.countDown()
      }
      await(stopped) shouldBe Nil
      assert(!astTask.started.await(300, TimeUnit.MILLISECONDS))
    }

    "complete at its limit and name the job whose task does not return" in withServer() { server =>
      val task = new TeardownTask
      val job = server.submitVerification(task, new Recorder[Unit]).get
      awaitLatch(task.started)
      try {
        val start = System.nanoTime()
        val stopped = server.stop(500.millis)
        await(stopped) shouldBe List("ver_id_0 has not ended.")
        val took = (System.nanoTime() - start) / 1000000
        took should (be >= 450L and be < 5000L)
        assert(!job.finished.isCompleted)
        // a second call returns the same future:
        server.stop() should be theSameInstanceAs stopped
        server.stop(1.second) should be theSameInstanceAs stopped
      } finally {
        task.releaseTeardown.countDown()
      }
      await(job.done) shouldBe Cancelled
    }

    "throw on a server that was never started" in withPool() { context =>
      val server = new TestJobServer()(context)
      an[IllegalStateException] should be thrownBy server.stop()
    }

    "also stop the jobs that have a stream" in withServer() { server =>
      val withStream = blockedTask()
      val stream = server.streamOfVerification(withStream)
      val withListener = blockedTask()
      val job = server.submitVerification(withListener, new Recorder[Unit]).get
      awaitLatch(withStream.started)
      awaitLatch(withListener.started)

      await(server.stop())
      await(stream) shouldBe List("before")
      await(job.done) shouldBe Cancelled
    }
  }

  "A server" should {

    "refuse a submission with an exception, and leave nothing behind, once the thread pool has been shut down" in withPool() { context =>
      val server = new TestJobServer(1)(context)
      await(server.start())
      def deliveryThreads = Thread.getAllStackTraces.keySet.asScala.filter(_.getName.endsWith("-delivery")).toSet
      val deliveryThreadsBefore = deliveryThreads
      context.executorService.shutdown()
      val listener = new Recorder[Unit]
      (1 to 3).foreach { _ =>
        a[RejectedExecutionException] should be thrownBy server.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), listener)
        server.countedVerificationJobs shouldBe 0
      }
      Thread.sleep(200)
      listener.messages shouldBe Nil
      listener.outcomes shouldBe empty
      eventually(deliveryThreads.subsetOf(deliveryThreadsBefore))
    }

    "be replaceable by a new server on the same execution context after it was stopped, and be startable again" in withPool() { context =>
      val first = new TestJobServer(3)(context)
      await(first.start())
      val task = blockedTask()
      val cancelledByStop = first.submitVerification(task, new Recorder[Unit]).get
      awaitLatch(task.started)
      await(first.stop())
      await(cancelledByStop.done) shouldBe Cancelled

      val second = new TestJobServer(3)(context)
      await(second.start())
      val listener = new Recorder[Unit]
      await(second.submitVerification(new ScriptedTask[Unit](Seq("m1"), ()), listener).get.done) shouldBe Completed(())
      listener.messages shouldBe List("m1")
      await(second.stop())

      await(first.start())
      val again = new Recorder[Unit]
      await(first.submitVerification(new ScriptedTask[Unit](Seq("m2"), ()), again).get.done) shouldBe Completed(())
      again.messages shouldBe List("m2")
      await(first.stop()) shouldBe Nil
    }
  }
}

/** For the test of a listener that fails fatally: the JVM that runs this is expected to be halted
  * with exit code 255. If it is not, it ends with exit code 0.
  */
object FatalListenerMain {
  def main(args: Array[String]): Unit = {
    val context = new DefaultVerificationExecutionContext(actorSystemName = "FatalListenerMain", threadPoolSize = Some(2))
    val server = new TestJobServer()(context)
    Await.result(server.start(), 30.seconds)
    val listener = new Recorder[Unit]
    listener.onEachMessage = _ => throw new OutOfMemoryError("thrown by a test")
    server.submitVerification(new ScriptedTask[Unit](Seq("m1", "m2"), ()), listener)
    Thread.sleep(20000)
    System.exit(0)
  }
}

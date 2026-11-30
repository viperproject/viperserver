// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import ch.qos.logback.classic.Logger
import viper.server.frontends.lsp
import scala.concurrent.{Future, Promise}
import viper.server.core.{Job, JobEngine, JobOutcome, ViperBackendConfig}
import scala.concurrent.ExecutionContext

import viper.server.frontends.lsp.VerificationSuccess._
import viper.server.frontends.lsp.VerificationState._

import viper.silver.verifier.AbstractError
import viper.silver.ast.Program
import scala.collection.mutable.HashSet
import viper.silver.ast.AbstractSourcePosition
import org.eclipse.lsp4j.Range
import org.eclipse.lsp4j
import viper.silver.ast.utility.lsp.RangePosition
import viper.silver.ast.HasLineColumn
import viper.silver.ast.LineColumnPosition

/** a parse of a file and the relay that its job reports to */
case class Parse(job: Job[Option[Program]], relay: Relay) {

  /** true once the parse has thrown; such a parse is not used for a verification again */
  def threw: Boolean = job.finished.value.exists(_.toOption.exists(_.isInstanceOf[JobOutcome.Failed]))

  /** The program of this parse for the verification that follows it (see `Job.programOf`). A
    * program is passed on as soon as the parser has returned it, while the relay may still be
    * storing the parse result. Without a program, the verification ends at once, and the verdict
    * that the IDE is then told is worked out from the errors of the parse. That end is therefore
    * passed on when the relay has handled these errors.
    */
  def program: Future[Option[Program]] = Job.programOf(job.finished.flatMap {
    case noProgram @ (JobOutcome.Completed(None) | JobOutcome.Failed(_)) => relay.errorsHandled.map(_ => noProgram)(ExecutionContext.parasitic)
    case other => Future.successful(other)
  }(ExecutionContext.parasitic))
}

/** a verification of a file, the relay that its job reports to, and the parse it takes its program from */
case class Verification(job: Job[Unit], relay: Relay, parse: Parse)

case class VerificationHandler(logger: Logger) {
  private var waitingOn: Option[Either[Parse, Verification]] = None

  def clearWaitingOn(): Unit = {
    logger.info(s"Waiting on is: $waitingOn")
    waitingOn match {
      case Some(Left(parse)) =>
        logger.warn(s"Discarding and stopping uncompleted AST job ${parse.job.id}.")
        parse.job.cancel()
      case _ =>
    }
    waitingOn = None
  }
  def waitOn(parse: Parse): Unit = {
    clearWaitingOn()
    waitingOn = Some(Left(parse))
  }
  def waitOn(ver: Verification): Unit = {
    // Do not `clearWaitingOn` since it contains the AST job we do not want to cancel
    waitingOn = Some(Right(ver))
  }

  def isVerifying: Boolean = waitingOn.exists(_.isRight)
  def isAstConstructing: Boolean = waitingOn.exists(_.isLeft)
  def astHandle: Option[Parse] = waitingOn.flatMap(_.left.toOption)
  def verHandle: Option[Verification] = waitingOn.flatMap(_.toOption)
}

object VerificationPhase {
  sealed trait VerificationPhase {
    val order: Int
  }
  case object ParseStart extends VerificationPhase {
    override val order = 0
  }
  case object ParseEnd extends VerificationPhase {
    override val order = 1
  }
  case object TypeckEnd extends VerificationPhase {
    override val order = 2
  }
  case object VerifyEnd extends VerificationPhase {
    override val order = 3
  }
}

trait VerificationManager extends ManagesLeaf {
  /** Stops the verification of this file and tells the IDE at once, without waiting for it to end. */
  def stopRunningVerification(): Future[Boolean] = {
    stop()
    coordinator.logger.trace(s"stopVerification has completed for ${file_uri}")
    val params = lsp.StateChangeParams(Ready.id, verificationCompleted = 0, verificationNeeded = 0, uri = file_uri)
    coordinator.sendStateChangeNotification(params, Some(this))
    Future.successful(true)
  }

  implicit def ec: ExecutionContext
  var lastPhase: Option[VerificationPhase.VerificationPhase] = None

  private var futureAst: Option[Future[Unit]] = None
  private var futureCancel: Option[Future[Unit]] = None
  private var futureVer: Option[Future[Unit]] = None
  private def anyFutureRunning: Boolean =
    futureAst.exists(!_.isCompleted) ||
      futureCancel.exists(!_.isCompleted) ||
      futureVer.exists(!_.isCompleted)

  var handler: VerificationHandler = VerificationHandler(coordinator.logger)
  def getInFuture[T](f: => T): Future[T] = {
    if (neverParsed) {
      runParseTypecheck(content)
    }
    // `futureAst` completes when the parser has returned, which is not when the relay has stored the parse result
    val future = futureAst.getOrElse(Future.successful(()))
    future.map(_ => this.synchronized(f))
  }

  //other
  var lastSuccess: VerificationSuccess = NA
  var internalErrorMessage: String = ""

  //state specific to one verification
  var is_aborting: Boolean = false
  var is_verifying: Boolean = false
  var state: VerificationState = Stopped
  var manuallyTriggered: Boolean = _
  var neverParsed: Boolean = true

  //verification results
  var jid: Int = -1
  var timeMs: Long = 0
  var parsingCompleted: Boolean = false
  var typeCheckingCompleted: Boolean = false

  // does not correspond to `diagnostics.size` when
  // there are errors in other files
  var errorCount: Int = 0
  var diagnosticCount: Int = 0

  // verification config cache when parse-only
  var lastCustomArgs: Option[String] = None
  var lastBackendClassName: Option[String] = None

  def prepareVerification(mt: Boolean): Unit = {
    manuallyTriggered = mt

    is_verifying = true
    is_aborting = false
    state = Stopped
    neverParsed = false
    timeMs = 0
    parsingCompleted = true
    typeCheckingCompleted = true
    internalErrorMessage = ""
  }

  /** Stops the verification of this file, if there is one, without waiting for it to end. The
    * returned future completes when the parse of the stopped run has returned: until then no
    * other parse may start that the stopped one could interfere with.
    */
  def stop(): Future[Unit] = {
    coordinator.logger.trace(s"stop verification of $file_uri")
    handler.verHandle match {
      case None => {
        coordinator.logger.trace(s"verification of $file_uri did not have to be stopped because there is no ongoing verification")
        Future.unit
      }
      case Some(run) => {
        coordinator.logger.info("Aborting running verification.")
        is_aborting = true
        run.relay.switchOff()
        run.parse.relay.switchOff()
        if (coordinator.server.stopVerification(run.job, Some(coordinator.localLogger))) {
          hintUnlessEnded(run.job, "verification", "It keeps a thread of ViperServer busy until it does.")
        }
        if (run.parse.job.cancel()) {
          hintUnlessEnded(run.parse.job, "parse", s"$filename is not verified again until it does.")
        }
        is_verifying = false
        lastSuccess = Aborted
        val parseReturned = run.parse.job.finished.map(_ => ())
        futureCancel = Some(parseReturned)
        handler.clearWaitingOn()
        parseReturned
      }
    }
  }

  /** A stopped job that ignores its interrupt goes on: a verification keeps its thread, and a
    * parse also keeps the next `Verify` of its file waiting. Nothing else tells the IDE: the
    * stop has long been answered by then.
    */
  private def hintUnlessEnded(stopped: Job[_], what: String, consequence: String): Unit = {
    val limit = coordinator.server.cancelLimit
    JobEngine.after(limit) {
      if (!stopped.finished.isCompleted) {
        coordinator.hint(s"The $what of $filename was stopped ${limit.toSeconds} seconds ago and has not ended. $consequence")
      }
    }
  }

  /** Run parsing and typechecking but no verification */
  def runParseTypecheck(loader: FileContent): Boolean = {
    coordinator.logger.info(s"construct AST for $filename")
    if (anyFutureRunning) {
      coordinator.logger.debug(s"Already running parse/typecheck or verification")
      return false
    }
    val backend = ViperBackendConfig(lastBackendClassName.getOrElse("silicon"), lastCustomArgs.getOrElse(""))
    startConstructAst(backend, loader, false)(_ => ()).isDefined
  }

  def reformatFile(): Option[String] = {
    coordinator.logger.info(s"reformatting the file $filename")
    coordinator.server.reformatFile(path.toString, Some(coordinator.localLogger))
  }

  /** Do full parsing, type checking and verification */
  def startVerification(backendClassName: String, customArgs: String, loader: FileContent, mt: Boolean): Future[Boolean] = {
    lastBackendClassName = Some(backendClassName)
    lastCustomArgs = Some(customArgs)
    val backend = ViperBackendConfig(backendClassName, customArgs)

    coordinator.logger.info(s"verify $filename ($backendClassName $customArgs)")
    if (handler.isVerifying) stop()
    futureCancel.getOrElse(Future.unit).map(_ => {
      lastPhase = None

      // a parse that threw is not used again
      handler.astHandle.filterNot(_.threw) match {
        // If an AST job is already running (due file edit or LSP features), reuse it instead of cancelling and rebuilding.
        case Some(existingAst) =>
          coordinator.logger.info(s"Reusing existing AST job ${existingAst.job.id} for verification")
          manuallyTriggered = mt
          bookVerification(existingAst, backend, backendClassName)
        // Otherwise, start a new AST job for verification.
        case None =>
          handler.clearWaitingOn()
          startConstructAst(backend, loader, mt)(bookVerification(_, backend, backendClassName)).getOrElse(false)
      }
    })
  }

  /** Books the verification of the program that `parse` yields; false if the server is busy. The
    * job is submitted before this file is reset for it. It is therefore given a program of its
    * own that is there only after the reset, so that it cannot report earlier.
    */
  private def bookVerification(parse: Parse, backend: ViperBackendConfig, backendClassName: String): Boolean = {
    val program = Promise[Option[Program]]()
    val receiver = relay(Some(backendClassName))
    coordinator.server.verifyAst(program.future, file.toString(), backend, receiver, Some(coordinator.localLogger)) match {
      case Some(job) =>
        try {
          this.resetContainers(false)
          this.resetDiagnostics(false)
          errorCount = 0
          diagnosticCount = 0
          handler.waitOn(Verification(job, receiver, parse))
          futureVer = Some(job.finished.map(_ => ()))
        } catch {
          case e: Throwable =>
            job.cancel()
            throw e
        }
        program.completeWith(parse.program)
        true
      case None =>
        // the parse stays on record and goes on
        false
    }
  }

  /** Starts a parse and puts it on record; None if it was refused. The relay of the parse handles
    * nothing before this file is reset for it and `andThen` has returned.
    */
  private def startConstructAst[T](backend: ViperBackendConfig, loader: FileContent, mt: Boolean)(andThen: Parse => T): Option[T] = {
    coordinator.logger.debug(s"startConstructAst")
    prepareVerification(mt)

    val params = lsp.StateChangeParams(lsp.VerificationState.ConstructingAst.id, filename = filename)
    coordinator.sendStateChangeNotification(params, Some(this))

    val receiver = relay(None)
    coordinator.server.constructAst(path.toString(), backend, receiver, Some(coordinator.localLogger), Some(loader)).map(job => {
      try {
        this.resetDiagnostics(true)
        val parse = Parse(job, receiver)
        futureAst = Some(job.finished.map(_ => ()))
        handler.waitOn(parse)
        andThen(parse)
      } finally {
        receiver.open()
      }
    })
  }

  def relay(backendClassName: Option[String]): Relay

  def processErrors(backendClassName: Option[String], errors: Seq[AbstractError], errorMsgPrefix: Option[String] = None): Unit = {
    val errMsgPrefixWithWhitespace = errorMsgPrefix.map(s => s"$s ").getOrElse("")
    val files = HashSet[String]()

    val diags = errors.map(err => {
      coordinator.logger.info(s"Handling error ${err.toString()}")
      var errorType: String = ""
      var phase: VerificationPhase.VerificationPhase = VerificationPhase.ParseEnd
      var severity = lsp4j.DiagnosticSeverity.Error
      if (err.fullId != null && err.fullId == "typechecker.error") {
        typeCheckingCompleted = false
        errorType = "Typechecker error"
      } else if (err.fullId != null && err.fullId == "parser.error") {
        parsingCompleted = false
        typeCheckingCompleted = false
        errorType = "Parser error"
      } else if (err.fullId != null && err.fullId == "typechecker.warning") {
        severity = lsp4j.DiagnosticSeverity.Warning
        errorType = "Typechecker warning"
      } else if (err.fullId != null && err.fullId == "parser.warning") {
        severity = lsp4j.DiagnosticSeverity.Warning
        errorType = "Parser warning"
      } else if (err.fullId != null && err.fullId == "verifier.warning") {
        severity = lsp4j.DiagnosticSeverity.Warning
        errorType = "Verification warning"
      } else {
        phase = VerificationPhase.VerifyEnd
        errorType = "Verification error"
      }

      val range = err.pos match {
        case sp: AbstractSourcePosition => lsp.Common.toRange(sp)
        case pos => {
          val start = lsp.Common.toPosition(pos)
          new Range(start, start)
        }
      }
      val rp = err.pos match {
        case sp: AbstractSourcePosition => RangePosition(sp.file, sp.start, sp.end.getOrElse(sp.start))
        case pos: HasLineColumn => RangePosition(path, pos, pos)
        case _ => RangePosition(path, LineColumnPosition(1, 1), LineColumnPosition(1, 1))
      }
      files.add(rp.file.toUri().toString())

      val errFullId = if(err.fullId != null) s"[${err.fullId}] " else ""
      val backendString = if (backendClassName.isDefined) s" [${backendClassName.get}]" else ""
      coordinator.logger.debug(s"$errorType:$backendString $errFullId" +
        s"${range.getStart.getLine + 1}:${range.getStart.getCharacter + 1} $errMsgPrefixWithWhitespace${err.readableMessage}s")

      val cachFlag: String = if(err.cached) " (cached)" else ""
      val message = s"$errMsgPrefixWithWhitespace${err.readableMessage}$cachFlag"
      (phase, Diagnostic(backendClassName, rp, message, severity, err.cached, errorMsgPrefix))
    })
    diagnosticCount += errors.size
    errorCount += diags.count(_._2.severity == lsp4j.DiagnosticSeverity.Error)
    diags.groupBy(d => d._1).foreach { case (phase, diags) =>
      this.addDiagnostic(phase.order <= VerificationPhase.TypeckEnd.order)(diags.map(_._2))
    }
  }
}

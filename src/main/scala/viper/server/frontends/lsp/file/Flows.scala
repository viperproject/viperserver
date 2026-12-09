// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import viper.server.core.{Job, JobListener, JobOutcome, ViperBackendConfig}
import viper.server.frontends.lsp
import viper.server.frontends.lsp.VerificationState._
import viper.server.frontends.lsp.VerificationSuccess
import viper.server.frontends.lsp.VerificationSuccess.VerificationSuccess
import viper.silver.ast
import viper.silver.ast.LineColumnPosition
import viper.silver.ast.utility.lsp.RangePosition
import viper.silver.parser.PProgram
import viper.silver.reporter._
import viper.silver.verifier.{AbortedExceptionally, AbstractError, ErrorMessage}

import java.nio.file.Path
import java.util.concurrent.CompletableFuture
import org.eclipse.lsp4j.TextEdit
import scala.collection.mutable.ArrayBuffer
import scala.util.control.NonFatal

/** Whatever holds the coordinator's parse flag: no two parses of a client may overlap, because
  * Silver keeps some of a parse's errors in one list for the JVM. A server has one client.
  */
trait ParseTurn

/** What gets the parse flag when the parse that holds it is over: the parse of the run, or one
  * Format Document.
  */
sealed trait ParseWaiter

/** The parse of a Format Document. It is not a job of the server: it cannot be cancelled. */
final class FormatParse extends ParseTurn

/** A Format Document for the file at `path` that has not been answered. */
final class FormatRequest(val path: Path) extends ParseWaiter {
  val answer: CompletableFuture[java.util.List[_ <: TextEdit]] = new CompletableFuture()
  /** the answer without edits: the text stays as it is */
  def reject(): Unit = answer.complete(java.util.Collections.emptyList[TextEdit]())
}

/** A parse of the root `root`, of the texts `texts`, with the parser options of `backend`. It holds
  * the parse flag from its start until the root's record is replaced, or until it has ended after
  * a cancel. Made under the coordinator's lock, together with the copy of the texts.
  *
  * What the job reports is only collected, on the job's delivery thread. Everything else happens
  * in `onDone`, which the engine calls last and once: the flow of a parse that returns.
  */
final class RootParse(val root: FileManager, val texts: Snapshot, val backend: ViperBackendConfig) extends ParseTurn with ParseWaiter with JobListener[Option[ast.Program]] {
  private val coordinator = root.coordinator

  // under the coordinator's lock:
  var job: Option[Job[Option[ast.Program]]] = None
  /** The requests that the record of this parse answers: those that waited when the texts were
    * copied, and those that arrive while these are still the current texts.
    */
  private val waited: ArrayBuffer[() => Unit] = ArrayBuffer.from(root.waitingRequests)
  def alsoAnswers(request: () => Unit): Unit = waited += request

  // on the delivery thread only:
  private val errors: ArrayBuffer[(Seq[AbstractError], Option[String])] = ArrayBuffer()
  private var tree: Option[(Boolean, PProgram)] = None

  override def onMessage(msg: Message): Unit = msg match {
    case PProgramReport(typeckSuccess, pProgram) => tree = Some((typeckSuccess, pProgram))
    case AstConstructionFailureMessage(_, res) => errors += ((res.errors, Some("Constructing the AST has failed:")))
    case ExceptionReport(e) => errors += ((Seq(AbortedExceptionally(e)), None))
    case InvalidArgumentsReport(_, errs) => errors += ((errs, Some(s"Invalid arguments have been passed to the backend ${backend.backend_name}:")))
    case WarningsDuringParsing(warnings) => errors += ((warnings, None))
    case WarningsDuringTypechecking(warnings) => errors += ((warnings, None))
    case m: Message =>
      coordinator.client.map{_.notifyUnhandledViperServerMessage(lsp.UnhandledViperServerMessageTypeParams(m.name, m.toString, lsp.LogLevel.Info.id))}
  }

  override def onDone(outcome: JobOutcome[Option[ast.Program]]): Unit = outcome match {
    case JobOutcome.Cancelled =>
      coordinator.logger.debug(s"the parse of ${root.filename} has ended after a cancel")
      coordinator.lock.synchronized {
        // the frontend never cancels the parse of a run that waits for it; the server does when it stops
        try coordinator.runOf(this).foreach(_.notCompleted())
        finally coordinator.parseOver(this)
      }
    case JobOutcome.Completed(program) => returned(program, None, started = true)
    case JobOutcome.Failed(cause) =>
      coordinator.logger.info(s"the parse of ${root.filename} has failed with cause $cause")
      returned(None, Some(Option(cause.getMessage).getOrElse(cause.toString)), started = true)
  }

  /** The parse could not be started. It goes through the steps of a parse that threw, with `why`
    * as its error. Called under the coordinator's lock, by whoever tried to start it.
    */
  def couldNotStart(why: String): Unit = {
    coordinator.logger.info(s"the parse of ${root.filename} could not be started: $why")
    returned(None, Some(why), started = false)
  }

  /** The steps of a parse that has returned, on one thread. `error` is why the parser
    * threw or, if not `started`, why the parse could not be started.
    */
  private def returned(program: Option[ast.Program], error: Option[String], started: Boolean): Unit = try {
    publish(program, error, started)
    store(featuresOfTree())
  } catch {
    case NonFatal(e) => coordinator.logger.error(s"handling the parse of ${root.filename} has failed: $e")
  } finally {
    // 6. the parse is over
    coordinator.lock.synchronized {
      // no run waits for a parse that is over: `runOf` relies on it
      try coordinator.runOf(this).foreach(_.failed(new IllegalStateException("the parse has ended without an answer for the run")))
      finally coordinator.parseOver(this)
    }
  }

  /** Step 1: the warnings and errors, before anything that the run of this parse sends. */
  private def publish(program: Option[ast.Program], error: Option[String], started: Boolean): Unit = {
    val failure: VerificationSuccess =
      if (error.isDefined) VerificationSuccess.Error
      else if (errors.exists(_._1.exists(root.isParserError))) VerificationSuccess.ParsingFailed
      else if (program.isEmpty) VerificationSuccess.TypecheckingFailed
      else VerificationSuccess.Success

    coordinator.lock.synchronized {
      try {
        val start = LineColumnPosition(1, 1)
        val diagnostics = errors.toSeq.flatMap(e => root.toDiagnostics(None, e._1, e._2)) ++ error.filterNot(_ => started).map(why =>
          Diagnostic(None, RangePosition(root.path, start, start), s"The file could not be parsed: $why", org.eclipse.lsp4j.DiagnosticSeverity.Error, false, None))
        if (coordinator.manages(root) && root.isRoot) root.replaceDiagnostics(true, diagnostics)
        coordinator.runOf(this).foreach(r => if (started) r.parseReturned(program, failure, error.getOrElse("")) else r.notStarted())
      } catch {
        // the run is answered whatever happens, and the record is stored all the same: the text is not parsed again
        case NonFatal(e) =>
          coordinator.logger.error(s"publishing what the parse of ${root.filename} has found has failed: $e")
          coordinator.runOf(this).foreach(_.failed(e))
      }
    }
  }

  /** Step 2: what the features need. A parse with a syntax error, or one that threw, has no tree.
    * This takes time and is done outside the lock.
    */
  private def featuresOfTree(): Option[Features] = try {
    tree.map(t => Features.of(t._1, t._2, coordinator.server.config.beginnerMode()))
  } catch {
    case NonFatal(e) =>
      coordinator.logger.error(s"working out the features of ${root.filename} has failed: $e")
      None
  }

  /** Steps 3 to 5: the record, the answers to the requests that waited for it, and the refresh
    * requests. Nothing is stored for a file that was closed meanwhile, or that is a leaf by now.
    */
  private def store(features: Option[Features]): Unit = coordinator.lock.synchronized {
    if (coordinator.manages(root) && root.isRoot) {
      val stored = root.record.flatMap(_.features)
      root.record = Some(ParseRecord(stored))
      try {
        // with a tree, this sets the project to the files that the tree imports
        features.foreach(fs => if (root.replaceFeatures(fs, stored)) root.record = Some(ParseRecord(Some(fs.phase))))
      } finally {
        // The versions that this parse read, of the root and of every file of its project. Whatever
        // has happened before, the text is not parsed again.
        root.projectManagers.foreach(_.foreach(m => m.parsed = texts.versions.get(Snapshot.key(m.file.path))))
      }
      if (coordinator.isCurrent(root)) root.answerAllWaiting() else root.answerWaiting(waited.toList)
      coordinator.refresh()
    }
  }
}

object RunState {
  sealed trait RunState
  /** the run has no verification yet: it waits for a parse */
  case object Waiting extends RunState
  case object Verifying extends RunState
  /** the verification was asked to cancel and has not ended */
  case object Stopping extends RunState
  /** the run has been answered */
  case object Over extends RunState
}

/** A `Verify` that has not been answered: the run of `file`, which `uri` names in the words of the
  * `Verify`. There is one run at a time. It is the listener of its verification.
  *
  * Everything in it is read and written under the coordinator's lock.
  */
final class Run(val file: FileManager, val uri: String, val backendClassName: String, val backend: ViperBackendConfig, val manuallyTriggered: Boolean) extends JobListener[Unit] {
  import RunState._
  private val coordinator = file.coordinator

  var state: RunState = Waiting
  def outstanding: Boolean = state != Over

  private var job: Option[Job[Unit]] = None
  private var timeMs: Long = 0
  private var progress: Option[ProgressCoordinator] = None

  /** errors together with the offending node's position: the same error at two positions is two errors */
  private var reportedErrors: Set[(AbstractError, Option[ast.Position])] = Set.empty
  private def key(err: AbstractError): (AbstractError, Option[ast.Position]) = err match {
    case err: ErrorMessage => (err, Some(err.offendingNode.pos))
    case _ => (err, None)
  }

  /** The parse of the run's input has returned: without a program the run is over, with `failure`
    * as its verdict, and with one the verification starts.
    */
  def parseReturned(program: Option[ast.Program], failure: VerificationSuccess, error: String): Unit = if (state == Waiting) program match {
    case None => completed(failure, error)
    case Some(program) =>
      // what the last verification added to the feature data goes
      file.resetContainers(false)
      val started = try {
        coordinator.server.verifyAst(program, file.file.toString(), backend, this, Some(coordinator.localLogger))
      } catch {
        case NonFatal(e) =>
          coordinator.logger.debug(s"Error starting the verification of ${file.filename}: $e")
          None
      }
      started match {
        case Some(j) =>
          job = Some(j)
          state = Verifying
        case None => notStarted()
      }
  }

  /** Handling the run has thrown. If it has no verification yet, it is over, as after a parse
    * that threw.
    */
  def failed(cause: Throwable): Unit =
    if (state == Waiting) completed(VerificationSuccess.Error, Option(cause.getMessage).getOrElse(cause.toString))

  /** the run cannot be carried out */
  def notStarted(): Unit = {
    state = Over
    coordinator.client.map{_.notifyVerificationNotStarted(lsp.VerificationNotStartedParams(uri))}
  }

  /** Asks the verification to cancel. The run is over when it has ended. */
  def stopVerification(): Unit = if (state == Verifying) {
    state = Stopping
    coordinator.logger.info("Aborting running verification.")
    job.foreach(j => coordinator.server.stopVerification(j, Some(coordinator.localLogger)))
  }

  private def completed(success: VerificationSuccess, error: String = ""): Unit = {
    state = Over
    coordinator.sendStateChangeNotification(lsp.StateChangeParams(PostProcessing.id, filename = file.filename))
    coordinator.sendStateChangeNotification(lsp.StateChangeParams(Ready.id, success = success.id,
      manuallyTriggered = if (manuallyTriggered) 1 else 0, filename = file.filename, time = timeMs.toDouble / 1000,
      verificationCompleted = 1, uri = uri, error = error))
  }

  /** ends a run that was stopped */
  def notCompleted(): Unit = {
    state = Over
    coordinator.sendStateChangeNotification(lsp.StateChangeParams(Ready.id, verificationCompleted = 0, verificationNeeded = 0, uri = uri))
  }

  private def addErrors(errors: Seq[AbstractError], prefix: Option[String] = None): Unit = {
    reportedErrors = reportedErrors ++ errors.map(key)
    val diagnostics = file.toDiagnostics(Some(backendClassName), errors, prefix)
    // nothing is shown for a file that was closed
    if (coordinator.manages(file)) file.addDiagnostic(false)(diagnostics)
  }

  /** What the verification reports is sent only while the run is not being stopped. A report that
    * cannot be handled is dropped: the verification goes on, and the run is answered when it ends.
    */
  override def onMessage(msg: Message): Unit = coordinator.lock.synchronized {
    try {
      if (state == Verifying) receive(msg)
    } catch {
      case NonFatal(e) => coordinator.logger.error(s"handling a report of the verification of ${file.filename} has failed: $e")
    }
  }

  override def onDone(outcome: JobOutcome[Unit]): Unit = coordinator.lock.synchronized {
    try {
      state match {
        case Verifying => outcome match {
          case JobOutcome.Completed(_) =>
            completed(if (reportedErrors.exists(e => file.isError(e._1))) VerificationSuccess.VerificationFailed else VerificationSuccess.Success)
          case JobOutcome.Failed(cause) =>
            coordinator.logger.info(s"the verification of ${file.filename} has failed with cause $cause")
            completed(VerificationSuccess.Error, Option(cause.getMessage).getOrElse(cause.toString))
          case JobOutcome.Cancelled => notCompleted()
        }
        case Stopping => notCompleted()
        case _ =>
      }
    } catch {
      // a run is answered whatever happens
      case NonFatal(e) =>
        coordinator.logger.error(s"handling the end of the verification of ${file.filename} has failed: $e")
        if (outstanding) notCompleted()
    }
  }

  private def receive(msg: Message): Unit = msg match {
    case StatisticsReport(m, f, p, _, _) =>
      progress = Some(new ProgressCoordinator(coordinator, p, f, m))
      coordinator.sendStateChangeNotification(lsp.StateChangeParams(VerificationRunning.id, progress = 0, filename = file.filename))
    case ExceptionReport(e) =>
      coordinator.logger.debug(s"ExceptionReport (${e.toString()})")
      addErrors(Seq(AbortedExceptionally(e)))
    case InvalidArgumentsReport(_, errors) =>
      addErrors(errors, Some(s"Invalid arguments have been passed to the backend $backendClassName:"))
    case EntitySuccessMessage(_, concerning, _, _) =>
      progress match {
        case None => coordinator.logger.debug("The backend must send a VerificationStart message before the ...Verified message.")
        case Some(p) =>
          p.updateProgress(lsp.BackendOutput(lsp.BackendOutputType.FunctionVerified, name = concerning.name))
          coordinator.sendStateChangeNotification(lsp.StateChangeParams(VerificationRunning.id, progress = p.toPercent, filename = file.filename))
      }
    case EntityFailureMessage(_, _, _, res, _) => addErrors(res.errors)
    case OverallSuccessMessage(_, verificationTime) => timeMs = verificationTime
    case OverallFailureMessage(_, verificationTime, failure) =>
      timeMs = verificationTime
      // Silicon reports its errors per entity and again here; Carbon reports them only here
      addErrors(failure.errors.filterNot(e => reportedErrors.contains(key(e))))
    case WarningsDuringVerification(warnings) => addErrors(warnings)
    // a verification reports these too, e.g. that no member was selected
    case WarningsDuringParsing(warnings) => addErrors(warnings)
    case WarningsDuringTypechecking(warnings) => addErrors(warnings)
    case QuantifierChosenTriggersMessage(qexp, triggers, oldTriggers) =>
      if (coordinator.manages(file)) file.handleQuantifierChosenTriggers(qexp, triggers, oldTriggers)
    case QuantifierInstantiationsMessage(quantifier, instantiations, magGen, maxCost) =>
      if (coordinator.manages(file)) file.handleQuantifierInstantiations(quantifier, instantiations, magGen, maxCost)
    case m: Message =>
      coordinator.client.map{_.notifyUnhandledViperServerMessage(lsp.UnhandledViperServerMessageTypeParams(m.name, m.toString, lsp.LogLevel.Info.id))}
  }
}

/** The texts of the open files as they are at one moment, with their versions. A parse reads these
  * from here and every other file from disk.
  */
final class Snapshot(texts: Map[Path, (TextVersion, String)]) extends viper.silver.ast.utility.DiskLoader {
  /** the versions of the texts of the files that were open */
  val versions: Map[Path, TextVersion] = texts.map { case (path, text) => path -> text._1 }

  override def loadContent(path: Path): scala.util.Try[String] =
    texts.get(Snapshot.key(path)).map(t => scala.util.Success(t._2)).getOrElse(super.loadContent(path))
}
object Snapshot {
  def key(path: Path): Path = path.toAbsolutePath.normalize()
}

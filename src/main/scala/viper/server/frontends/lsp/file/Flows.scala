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

/** What holds the coordinator's parse flag, or waits for it: the parse of a root, or a Format
  * Document. No two parses of a client may overlap, because Silver keeps some of a parse's errors
  * in one list for the JVM. The IDE starts its server for one client (`--singleClient`); the
  * parses of two clients of one server can overlap.
  */
sealed trait ParseTurn

/** A Format Document for the file at `path` that has not been answered. Its parse is not a job of
  * the server: it cannot be cancelled.
  */
final class FormatRequest(val path: Path) extends ParseTurn {
  val answer: CompletableFuture[java.util.List[_ <: TextEdit]] = new CompletableFuture()
  /** the answer without edits: the text stays as it is */
  def reject(): Unit = answer.complete(java.util.Collections.emptyList[TextEdit]())
}

/** A parse of the root `root`, of the texts `texts`, with the parser options of `backend`. `run`
  * is the run whose input it parses, if it was made for one. It holds the parse flag from its
  * start until the root's record is replaced, or until it has ended after a cancel. Made under
  * the coordinator's lock, together with the copy of the texts.
  *
  * What the job reports is only collected, on the job's delivery thread. Everything else happens
  * in `onDone`, which the engine calls last and once: the flow of a parse that returns.
  */
final class RootParse(val root: FileManager, val texts: Snapshot, val backend: ViperBackendConfig, val run: Option[Run])
  extends ParseTurn with JobListener[Option[ast.Program]] {
  private val coordinator = root.coordinator

  // under the coordinator's lock:
  var job: Option[Job[Option[ast.Program]]] = None
  /** the run that waits for this parse; a run that was stopped meanwhile does not, and the parse goes on as the parse of a root */
  private def waitingRun: Option[Run] = run.filter(_.state == RunState.Waiting)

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
        waitingRun.foreach(_.notCompleted())
        coordinator.parseOver()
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

  /** nothing is published or stored for a file that was closed meanwhile, or that is a leaf by now */
  private def isManagedRoot: Boolean = coordinator.manages(root) && root.isRoot

  /** What follows when a parse has returned, on one thread: first `publish`, under the lock; then
    * what the features need is worked out from the tree, which takes time and is done outside the
    * lock; then `store`, under the lock; and at last the parse flag is released. `error` is why
    * the parser threw or, if not `started`, why the parse could not be started.
    */
  private def returned(program: Option[ast.Program], error: Option[String], started: Boolean): Unit = try {
    publish(program, error, started)
    // a parse with a syntax error, or one that threw, has no tree
    val features = tree.map(t => Features.of(t._1, t._2, coordinator.server.config.beginnerMode()))
    store(features)
  } catch {
    case NonFatal(e) =>
      coordinator.logger.error(s"handling the parse of ${root.filename} has failed: $e")
      coordinator.lock.synchronized {
        // a run is answered whatever happens, and the text is not parsed again
        waitingRun.foreach(_.failed(e))
        noteVersions()
      }
  } finally coordinator.lock.synchronized(coordinator.parseOver())

  /** The warnings and errors of the parse replace those of the last one, and the root's project
    * becomes the files that the tree imports. Then the run that waits for this parse goes on: it
    * is answered, or its verification starts. What that verification reports comes after the
    * errors of the parse, and finds the files of the project.
    */
  private def publish(program: Option[ast.Program], error: Option[String], started: Boolean): Unit = {
    val failure: VerificationSuccess =
      if (error.isDefined) VerificationSuccess.Error
      else if (errors.exists(_._1.exists(root.isParserError))) VerificationSuccess.ParsingFailed
      else if (program.isEmpty) VerificationSuccess.TypecheckingFailed
      else VerificationSuccess.Success

    coordinator.lock.synchronized {
      if (isManagedRoot) {
        val start = LineColumnPosition(1, 1)
        val diagnostics = errors.toSeq.flatMap(e => root.toDiagnostics(None, e._1, e._2)) ++ error.filterNot(_ => started).map(why =>
          Diagnostic(None, RangePosition(root.path, start, start), s"The file could not be parsed: $why", org.eclipse.lsp4j.DiagnosticSeverity.Error, false, None))
        root.replaceDiagnostics(true, diagnostics)
        tree.foreach(t => root.setupProject(t._2.imports.flatMap(_.resolved).map(_.toUri().toString()).toSet))
      }
      waitingRun.foreach(r => if (started) r.parseReturned(program, failure, error.getOrElse("")) else r.notStarted())
    }
  }

  /** What the features need replaces what is stored, and the versions that the parse read are
    * noted: the record is of the texts of this parse now. The requests that waited for it are
    * answered if these are the current texts, and the IDE is asked to fetch again what it does
    * not ask for by itself.
    */
  private def store(features: Option[Features]): Unit = coordinator.lock.synchronized {
    if (isManagedRoot) {
      features.foreach(root.replaceFeatures)
      noteVersions()
      if (coordinator.isCurrent(root)) root.answerAllWaiting()
      coordinator.refresh()
    }
  }

  /** Notes the versions that this parse read, of the root and of every file of its project. A
    * root is parsed again when one of them is no longer the current version.
    */
  private def noteVersions(): Unit = if (isManagedRoot)
    root.projectManagers.foreach(_.foreach(m => m.parsed = texts.versions.get(Snapshot.key(m.file.path))))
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

/** A `Verify` that has not been answered: the run of `file`. There is one run at a time. It is
  * the listener of its verification.
  *
  * Everything in it is read and written under the coordinator's lock.
  */
final class Run(val file: FileManager, val backend: ViperBackendConfig, val manuallyTriggered: Boolean) extends JobListener[Unit] {
  import RunState._
  private val coordinator = file.coordinator
  /** the file as the `Verify` named it: its manager is found by that name */
  private val uri = file.file_uri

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
  def parseReturned(program: Option[ast.Program], failure: VerificationSuccess, error: String): Unit = program match {
    case None => completed(failure, error)
    case Some(program) =>
      // what the last verification added to the feature data goes
      file.resetContainers(false)
      val started = try {
        coordinator.server.verify(file.file.toString(), backend, program, this, Some(coordinator.localLogger))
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

  /** the parse or the verification of the run has failed, or handling its parse has thrown: the run is over */
  def failed(cause: Throwable): Unit =
    completed(VerificationSuccess.Error, Option(cause.getMessage).getOrElse(cause.toString))

  /** the run cannot be carried out */
  def notStarted(): Unit = {
    state = Over
    coordinator.client.map{_.notifyVerificationNotStarted(lsp.VerificationNotStartedParams(uri))}
  }

  /** Asks the verification to cancel. The run is over when it has ended. */
  def stopVerification(): Unit = {
    state = Stopping
    coordinator.logger.info("Aborting running verification.")
    job.foreach(j => if (j.cancel()) coordinator.logger.info(s"verification stopped for job #${j.id}"))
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
    coordinator.sendNotCompleted(uri)
  }

  private def addErrors(errors: Seq[AbstractError], prefix: Option[String] = None): Unit = {
    reportedErrors = reportedErrors ++ errors.map(key)
    file.addDiagnostic(false)(file.toDiagnostics(Some(backend.backend_name), errors, prefix))
  }

  /** What the verification reports is sent only while the run is not being stopped. The file of a
    * run is open as long as the run is not being stopped. If handling a report throws, the engine
    * logs it and goes on with the next one.
    */
  override def onMessage(msg: Message): Unit = coordinator.lock.synchronized {
    if (state == Verifying) receive(msg)
  }

  override def onDone(outcome: JobOutcome[Unit]): Unit = coordinator.lock.synchronized {
    state match {
      case Verifying => outcome match {
        case JobOutcome.Completed(_) =>
          completed(if (reportedErrors.exists(e => file.isError(e._1))) VerificationSuccess.VerificationFailed else VerificationSuccess.Success)
        case JobOutcome.Failed(cause) =>
          coordinator.logger.info(s"the verification of ${file.filename} has failed with cause $cause")
          failed(cause)
        case JobOutcome.Cancelled => notCompleted()
      }
      case Stopping => notCompleted()
      case _ =>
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
      addErrors(errors, Some(s"Invalid arguments have been passed to the backend ${backend.backend_name}:"))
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
    case WarningsDuringTypechecking(warnings) => addErrors(warnings)
    case QuantifierChosenTriggersMessage(qexp, triggers, oldTriggers) =>
      file.handleQuantifierChosenTriggers(qexp, triggers, oldTriggers)
    case QuantifierInstantiationsMessage(quantifier, instantiations, magGen, maxCost) =>
      file.handleQuantifierInstantiations(quantifier, instantiations, magGen, maxCost)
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

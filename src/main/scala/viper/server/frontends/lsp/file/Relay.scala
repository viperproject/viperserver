// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import viper.server.core.{JobListener, JobOutcome}
import viper.server.frontends.lsp
import viper.server.frontends.lsp.VerificationState._
import viper.server.frontends.lsp.VerificationSuccess._
import viper.silver.ast
import viper.silver.reporter._
import viper.silver.verifier.{AbortedExceptionally, AbstractError, ErrorMessage}
import viper.server.frontends.lsp.file.ProgressCoordinator
import viper.silver.parser._

import scala.concurrent.{Await, Future, Promise}
import scala.concurrent.duration.Duration

trait MessageHandler extends ProjectManager with VerificationManager with QuantifierCodeLens with QuantifierInlayHints with SignatureHelp {
  override def relay(backendClassName: Option[String], parse: Option[Relay]): Relay = new Relay(this, backendClassName, parse)

  var progress: ProgressCoordinator = null

  private def determineSuccess(code: Int, noProgram: Boolean): VerificationSuccess = {
    if (code != 0) {
      Error
    } else if (!parsingCompleted) {
      ParsingFailed
    } else if (!typeCheckingCompleted || noProgram) {
      // without a program nothing was verified, whatever kind of error the parse reported
      TypecheckingFailed
    } else if (errorCount != 0) {
      VerificationFailed
    } else {
      lsp.VerificationSuccess.Success
    }
  }

  /** Tells the IDE how a verification has ended. `code` is 0, or -1 for a verification that
    * failed for the reason `error`. `noProgram` says that its parse did not yield a program.
    */
  def completionHandler(code: Int, error: String = "", noProgram: Boolean = false): Unit = {
    try {
      coordinator.logger.debug(s"completionHandler is called with code $code")

      var params: lsp.StateChangeParams = null
      var success = NA
      val mt = if (this.manuallyTriggered) 1 else 0

      // inform client about postProcessing
      success = determineSuccess(code, noProgram)
      params = lsp.StateChangeParams(PostProcessing.id, filename = filename)
      coordinator.sendStateChangeNotification(params, Some(this))

      // notify client about outcome of verification
      params = lsp.StateChangeParams(Ready.id, success = success.id, manuallyTriggered = mt,
        filename = filename, time = timeMs.toDouble / 1000, verificationCompleted = 1, uri = file_uri,
        error = error)
      coordinator.sendStateChangeNotification(params, Some(this))

      if (code != 0 && code != 1 && code != 899) {
        coordinator.logger.debug(s"Verification Backend Terminated Abnormally: with code $code")
      }

      // reset for next verification
      lastSuccess = success
      if (success == VerificationFailed || success == Success)
        lastPhase = Some(VerificationPhase.VerifyEnd)
      timeMs = 0
    } catch {
      case e: Throwable =>
        coordinator.client.map{_.notifyVerificationNotStarted(lsp.VerificationNotStartedParams(file_uri))}
        coordinator.logger.debug(s"Error handling verification completion: $e")
    }
  }
}

/** Receives what one job reports and passes it on to the IDE: the job of a parse if
  * `backendClassName` is None, and of a verification with that backend otherwise.
  *
  * `parse` is the relay of the parse that a verification takes its program from, if there is
  * one. The relay of the verification handles nothing before that relay has handled everything:
  * the backend runs meanwhile, but what it reports reaches the IDE after the results of the
  * parse, and the verdict is worked out when the outcome of the parse and its errors are known.
  */
class Relay(task: MessageHandler, backendClassName: Option[String], parse: Option[Relay]) extends JobListener[Any] {
  val coordinator = task.coordinator

  private val endedPromise = Promise[JobOutcome[Any]]()
  /** completes when this relay has handled everything that its job reported, with how the job ended */
  def ended: Future[JobOutcome[Any]] = endedPromise.future

  /** set when the run of this relay is stopped, and never cleared: from then on the relay drops
    * everything, also when the file has started its next run meanwhile */
  @volatile private var off = false
  def switchOff(): Unit = off = true

  /** on the job's own thread, which has nothing else to do; a relay that is off drops everything anyway */
  private def awaitTurn(): Unit = if (!off) parse.foreach(p => Await.ready(p.ended, Duration.Inf))
  /** whether the parse has ended without a program; to be read after `awaitTurn` */
  private def noProgram: Boolean = parse.exists(_.ended.value.exists(_.toOption.contains(JobOutcome.Completed(None))))

  /**
    * errors together with the offending node's position (only for errors that have an offending node (i.e. implement
    * `ErrorMessage`). Storing the position along with the error fixes the issue that two errors with offending nodes
    * at different position just get dropped.
    */
  var reportedErrors: Set[(AbstractError, Option[ast.Position])] = Set.empty
  /** helper function to add an error to `reportedErrors` */
  private def markErrorAsReported(err: AbstractError): Unit = err match {
    case err: ErrorMessage => reportedErrors = reportedErrors + ((err, Some(err.offendingNode.pos)))
    case _ => reportedErrors = reportedErrors + ((err, None))
  }
  /** helper function to add errors to `reportedErrors` */
  private def markErrorsAsReported(errs: Seq[AbstractError]): Unit = errs.foreach(markErrorAsReported)
  /** helper function to check whether an error is contained in `reportedErrors` */
  private def hasAlreadyBeenReported(err: AbstractError): Boolean = err match {
    case err: ErrorMessage => reportedErrors.contains((err, Some(err.offendingNode.pos)))
    case _ => reportedErrors.contains((err, None))
  }

  override def onMessage(msg: Message): Unit = {
    awaitTurn()
    receive(msg)
  }

  override def onDone(outcome: JobOutcome[Any]): Unit = try {
    awaitTurn()
    if (off) {
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] ignoring the end of the job because we are aborting: $outcome")
    } else outcome match {
      case JobOutcome.Completed(_) =>
        coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] the job has completed")
        if (backendClassName.isDefined) task.completionHandler(0, noProgram = noProgram)
      case JobOutcome.Cancelled =>
        // whoever cancelled the job tells the IDE
        coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] the job was cancelled")
      case JobOutcome.Failed(cause) =>
        coordinator.logger.info(s"[receive@${task.filename}/${backendClassName.isDefined}] the job has failed with cause $cause")
        if (backendClassName.isDefined) task.completionHandler(-1, Option(cause.getMessage).getOrElse(cause.toString)) // no success
    }
  } finally {
    endedPromise.success(outcome)
  }

  private def receive(msg: Message): Unit = msg match {
    case m if off =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] ignoring message because we are aborting: $m")

    case PProgramReport(typeckSuccess, pProgram) =>
      // New project
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] got new pProgram for ${task.filename}")
      val files = pProgram.imports.flatMap(_.resolved).map(_.toUri().toString()).toSet
      task.setupProject(files)
      val parseSuccess = pProgram.errors.isEmpty
      val phase = if (typeckSuccess) VerificationPhase.TypeckEnd
        else if (parseSuccess) VerificationPhase.ParseEnd
        else VerificationPhase.ParseStart
      if (typeckSuccess || task.lastPhase.forall(_.order <= phase.order)) {
        task.resetContainers(true)
        task.lastPhase = Some(phase)

        val beginnerMode = coordinator.server.config.beginnerMode()
        task.addCodeLens(true)(HasCodeLens(pProgram))
        task.addDocumentSymbol(true)(HasDocumentSymbol(pProgram).toSeq)
        task.addHoverHint(true)(HasHoverHints(pProgram))
        task.addGotoDefinition(true)(HasGotoDefinitions(pProgram))
        task.addFindReferences(true)(HasReferenceTos(pProgram))
        task.addFoldingRange(true)(HasFoldingRanges(pProgram))
        task.addInlayHint(true)(HasInlayHints(pProgram, beginnerMode))
        task.addSemanticHighlight(true)(HasSemanticHighlights(pProgram))
        task.addSignatureHelp(true)(HasSignatureHelps(pProgram))
        task.addSuggestionScopeRange(true)(HasSuggestionScopeRanges(pProgram))
        task.addCompletionProposal(true)(HasCompletionProposals(pProgram))
      }
    case StatisticsReport(m, f, p, _, _) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] StatisticsReport")
      task.progress = new ProgressCoordinator(coordinator, p, f, m)
      val params = lsp.StateChangeParams(VerificationRunning.id, progress = 0, filename = task.filename)
      coordinator.sendStateChangeNotification(params, Some(task))
    case AstConstructionFailureMessage(_, res) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] AstConstructionFailureMessage")
      markErrorsAsReported(res.errors)
      task.processErrors(backendClassName, res.errors, Some("Constructing the AST has failed:"))
    case ExceptionReport(e) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] ExceptionReport (${e.toString()}, ${e.getStackTrace().toString()})")
      task.processErrors(backendClassName, Seq(AbortedExceptionally(e)))
    case InvalidArgumentsReport(_, errors) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] InvalidArgumentsReport")
      markErrorsAsReported(errors)
      task.processErrors(backendClassName, errors, Some(s"Invalid arguments have been passed to the backend $backendClassName:"))
    case EntitySuccessMessage(_, concerning, _, _) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] EntitySuccessMessage")
      if (task.progress == null) {
        coordinator.logger.debug("The backend must send a VerificationStart message before the ...Verified message.")
      } else {
        val output = lsp.BackendOutput(lsp.BackendOutputType.FunctionVerified, name = concerning.name)
        task.progress.updateProgress(output)
        val progressPercentage = task.progress.toPercent
        val params = lsp.StateChangeParams(VerificationRunning.id, progress = progressPercentage, filename = task.filename)
        coordinator.sendStateChangeNotification(params, Some(task))
      }
    case EntityFailureMessage(_, _, _, res, _) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] EntityFailureMessage")
      markErrorsAsReported(res.errors)
      task.processErrors(backendClassName, res.errors)
    case OverallSuccessMessage(_, verificationTime) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] OverallSuccessMessage")
      task.state = VerificationReporting
      task.timeMs = verificationTime
      // the completion handler is not yet invoked (but in `onDone`)
    case OverallFailureMessage(_, verificationTime, failure) =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] OverallFailureMessage")
      task.state = VerificationReporting
      task.timeMs = verificationTime
      // we filter `failure.errors` such that only new errors are reported
      // this is important since Silicon provides errors as part of EntityFailureMessages and the OverallFailureMessage
      // where else Carbon does not produce EntityFailureMessages (except for cached members in which case
      // ViperServer produces EntitySuccessMessage and EntityFailureMessages)
      val newErrors = failure.errors.filterNot(hasAlreadyBeenReported)
      markErrorsAsReported(newErrors)
      task.processErrors(backendClassName, newErrors)
    case WarningsDuringParsing(warnings) =>
      markErrorsAsReported(warnings)
      task.processErrors(backendClassName, warnings)
    case WarningsDuringTypechecking(warnings) =>
      markErrorsAsReported(warnings)
      task.processErrors(backendClassName, warnings)
    case WarningsDuringVerification(warnings) =>
      markErrorsAsReported(warnings)
      task.processErrors(backendClassName, warnings)
    // the completion handler is not yet invoked (but in `onDone`)
    case QuantifierChosenTriggersMessage(qexp, triggers, oldTriggers) =>
      coordinator.logger.trace(s"[receive@${task.filename}/${backendClassName.isDefined}] QuantifierChosenTriggersMessage")
      task.handleQuantifierChosenTriggers(qexp, triggers, oldTriggers)
    case QuantifierInstantiationsMessage(quantifier, instantiations, magGen, maxCost) =>
      coordinator.logger.trace(s"[receive@${task.filename}/${backendClassName.isDefined}] QuantifierInstantiationsMessage")
      task.handleQuantifierInstantiations(quantifier, instantiations, magGen, maxCost)
    case m: Message =>
      coordinator.logger.debug(s"[receive@${task.filename}/${backendClassName.isDefined}] Message")
      coordinator.client.map{_.notifyUnhandledViperServerMessage(lsp.UnhandledViperServerMessageTypeParams(m.name, m.toString, lsp.LogLevel.Info.id))}
  }
}

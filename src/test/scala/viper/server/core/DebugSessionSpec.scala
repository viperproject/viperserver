// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2025 ETH Zurich.

package viper.server.core

import org.eclipse.lsp4j.{MessageActionItem, MessageParams, Position, PublishDiagnosticsParams, Range, ShowMessageRequestParams}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatest.Assertion
import viper.server.ViperConfig
import viper.server.frontends.lsp._
import viper.server.frontends.lsp.debug.{DebugLaunchRequest, StartedDebugSession}
import viper.silicon.debugger.{DebugRenderer, ObligationModel}
import viper.server.utility.ViperAstGenerator
import viper.silver.logger.SilentLogger
import viper.silver.reporter.OverallFailureMessage

import java.nio.file.Paths
import java.util.concurrent.CompletableFuture
import scala.concurrent.duration._
import scala.concurrent.{Await, Future}
import scala.language.postfixOps

/**
  * End-to-end tests of debug sessions as ViperServer manages them: a debug session is started for a
  * verification error, commands are issued against it, and it is torn down again.
  *
  * These tests exercise the code paths behind the debug adapter but not the Debug Adapter Protocol itself; see
  * `DebugAdapterSpec` for that. They are structured like `CoreServerSpec`, with one execution context per test
  * case.
  */
class DebugSessionSpec extends AnyWordSpec with Matchers {

  private val debug_error_file = "src/test/resources/viper/debug_error.vpr"
  private val debug_func_error_file = "src/test/resources/viper/debug_func_error.vpr"
  private val execution_context_terminate_timeout_ms = 5000

  private def uriOf(file: String): String = Paths.get(file).toAbsolutePath.toUri.toString

  /** The position (0-based, as in LSP) of the failing assertion in `debug_error.vpr`. */
  private val failingAssertion = (11, 9)
  private val failingAssertionMessage = "Assert might fail. Assertion x.f > 5 might not hold."

  /** Starts a server with a connected coordinator, runs the test code, and shuts everything down again. */
  private def withCoordinator(testCode: (ClientCoordinator, ViperServerService, VerificationExecutionContext) => Future[Assertion]): Assertion = {
    val context = new DefaultVerificationExecutionContext()
    val logFile = Paths.get("logs", s"viperserver_debug_${System.currentTimeMillis()}.log").toFile
    logFile.getParentFile.mkdirs
    logFile.createNewFile()
    val config = new ViperConfig(Seq("--logLevel", "INFO", "--logFile", logFile.getAbsolutePath))
    val server = new ViperServerService(config)(context)

    val fut = server.start().flatMap({ _ =>
      val coordinator = new ClientCoordinator(server)(context)
      coordinator.setClient(new SilentClient())
      testCode(coordinator, server, context).transformWith(res => {
        coordinator.debug.closeAll("the test has finished").transformWith(_ => Future.fromTry(res))(context)
      })(context)
    })(context)

    val withShutdown = fut.transformWith(res => server.stop().transformWith(_ => Future.fromTry(res))(context))(context)
    // A generous timeout, but not unbounded: a hanging session should fail the test rather than the build.
    val res = Await.result(withShutdown, 10 minutes)
    context.terminate(execution_context_terminate_timeout_ms.toLong)
    res
  }

  private def launchRequest(backend: String = "silicon", restrictToMember: Boolean): DebugLaunchRequest =
    DebugLaunchRequest(
      uri = uriOf(debug_error_file),
      backend = backend,
      customArgs = "",
      position = Some(failingAssertion),
      message = Some(failingAssertionMessage),
      restrictToMember = restrictToMember,
      withCounterexample = true)

  /** Starts a session and opens the proof obligation of the failure the user asked about. */
  private def startSession(coordinator: ClientCoordinator, restrictToMember: Boolean = true)
                          (implicit ctx: VerificationExecutionContext): Future[(StartedDebugSession, ObligationModel)] =
    coordinator.debug.start(launchRequest(restrictToMember = restrictToMember), _ => ()).flatMap {
      case Left(err) => Future.failed(new AssertionError(s"starting the session failed: $err"))
      case Right(started) =>
        assert(started.selected >= 0, "the failure the user asked about should have been found")
        started.session.run(_.openObligation(started.selected)).map { res =>
          assert(res.ok, s"opening the obligation failed: ${res.messages.map(_.text).mkString("; ")}")
          (started, res.obligation.get)
        }
    }

  "The verification debugger" should {

    "open a proof obligation for a verification error" in withCoordinator { (coordinator, _, context) =>
      implicit val ctx: VerificationExecutionContext = context
      startSession(coordinator).map { case (started, obl) =>
        assert(started.failures.nonEmpty)
        assert(obl.assertion != null)
        assert(obl.originalError.message.contains("might not hold"))
        // The obligation of this program has a branch condition, a store and a heap chunk.
        assert(obl.branchConditions.nonEmpty)
        assert(obl.store.nonEmpty)
        assert(obl.heaps.nonEmpty)
        assert(obl.assumptions.nonEmpty)
        assert(DebugRenderer.renderObligation(obl).contains("Original Error:"))
        // The debug run computes a counterexample for the failure, which comes with the obligation.
        assert(obl.counterexample.isDefined, "no counterexample was computed")
        val ce = obl.counterexample.get
        assert(!ce.stale)
        assert(ce.sections.exists(_.nodes.exists(_.label.startsWith("i -> "))),
          s"expected a value for i, got: ${ce.sections.flatMap(_.nodes).map(_.label).mkString(", ")}")
      }
    }

    "recompute the counterexample from the assumptions the user added" in withCoordinator { (coordinator, _, context) =>
      implicit val ctx: VerificationExecutionContext = context
      for {
        (started, _) <- startSession(coordinator)
        session = started.session
        // Adding an assumption invalidates the counterexample, ...
        added <- session.run(_.addAssumption("i == 4", free = true))
        // ... and proving again produces one that satisfies it.
        proved <- session.run(_.prove())
      } yield {
        assert(added.obligation.exists(_.counterexample.exists(_.stale)),
          "the counterexample should be marked as out of date after an assumption was added")
        assert(proved.proved.contains(false))
        val ce = proved.obligation.flatMap(_.counterexample)
        assert(ce.exists(!_.stale))
        val values = ce.toSeq.flatMap(_.sections.filter(_.key == "current").flatMap(_.nodes.map(_.label)))
        assert(values.contains("i -> 4"), s"expected i to be 4, got: ${values.mkString(", ")}")
      }
    }

    "report that the obligation cannot be proved, and accept a free assumption" in withCoordinator { (coordinator, _, context) =>
      implicit val ctx: VerificationExecutionContext = context
      for {
        (started, obl) <- startSession(coordinator)
        session = started.session
        proveRes <- session.run(_.prove())
        assumptionsBefore = obl.assumptions.length
        addRes <- session.run(_.addAssumption("i > 3", free = true))
      } yield {
        assert(proveRes.proved.contains(false), "the obligation must not be provable")
        assert(addRes.ok, s"adding an assumption failed: ${addRes.messages.map(_.text).mkString("; ")}")
        assert(addRes.obligation.exists(_.assumptions.length > assumptionsBefore))
        // The CLI prints the assumption in a section of its own, after those of the program.
        val text = DebugRenderer.renderObligation(addRes.obligation.get)
        val section = "Assumptions added by assume i > 3:"
        assert(text.contains(section) && text.indexOf("Assumptions:") < text.indexOf(section), text)
        assert(!text.contains("(added by: assume"), "the section title names the command, the assumptions need not")
      }
    }

    "expand an assumption and change the print configuration" in withCoordinator { (coordinator, _, context) =>
      implicit val ctx: VerificationExecutionContext = context
      for {
        (started, obl) <- startSession(coordinator)
        session = started.session
        // Showing internal assumptions must reveal at least as many nodes as before.
        withInternal <- session.run(_.setPrintConfig(
          viper.silicon.debugger.PrintConfigModel(printInternal = true, nChildrenToShow = 5, hierarchyLevel = 2,
            printAxioms = false, printInternalTermRepresentation = false, printOldHeaps = false)))
        expandable = obl.assumptions.find(_.childCount > 0).map(_.id)
        expanded <- expandable match {
          case Some(id) => session.run(_.expand(id))
          case None => Future.successful(Right(Seq.empty))
        }
      } yield {
        assert(withInternal.ok)
        assert(withInternal.obligation.exists(_.assumptions.length >= obl.assumptions.length))
        expanded match {
          case Right(nodes) => assert(expandable.isEmpty || nodes.nonEmpty)
          case Left(err) => fail(s"expanding a node failed: $err")
        }
      }
    }

    // Regression test: a counterexample's native model can contain a quantified function interpretation (e.g.
    // Z3 representing a function's value with a `forall`-bodied entry), which Silver's model parser cannot parse.
    // Before the fix, that parse failure was an uncaught exception that aborted the whole debug verification
    // before the debug session was even created, surfacing to the user as "the verification did not run with
    // debugging enabled" for any program that has a function, regardless of where the actual error is.
    "still produce a debug session for a program with a function, even if its counterexample model can't be parsed" in
      withCoordinator { (coordinator, _, context) =>
        implicit val ctx: VerificationExecutionContext = context
        val request = DebugLaunchRequest(
          uri = uriOf(debug_func_error_file),
          backend = "silicon",
          customArgs = "",
          position = Some((0, 10)),
          message = Some("Postcondition of f might not hold."),
          restrictToMember = true,
          withCounterexample = true)
        coordinator.debug.start(request, _ => ()).map {
          case Left(err) => fail(s"debug session failed to start: $err")
          case Right(started) => assert(started.failures.nonEmpty)
        }
      }

    "refuse to debug a backend other than Silicon" in withCoordinator { (coordinator, _, context) =>
      implicit val ctx: VerificationExecutionContext = context
      coordinator.debug.start(launchRequest(backend = "carbon", restrictToMember = false), _ => ()).map { res =>
        assert(res.isLeft)
        assert(!coordinator.debug.hasSession)
      }
    }

    "allow a normal verification after the session has been closed" in withCoordinator { (coordinator, server, context) =>
      implicit val ctx: VerificationExecutionContext = context
      for {
        _ <- startSession(coordinator)
        _ <- coordinator.debug.closeAll("the test closes the session")
        _ = assert(!coordinator.debug.hasSession)
        // Verifying again must work, i.e. the debug run must not have left the server in a broken state
        // (in particular, Silicon's global configuration must not still be the one of the debug run).
        program = new ViperAstGenerator(SilentLogger().get).generateViperAst(debug_error_file).get
        jid = server.verify(debug_error_file, SiliconConfig(List("--disableCaching")), program)
        messages <- ViperCoreServerUtils.getMessagesFuture(server, jid)
      } yield {
        assert(jid.id >= 0)
        assert(messages.exists(_.isInstanceOf[OverallFailureMessage]),
          s"expected the verification to fail again, got: ${messages.map(_.name).mkString(", ")}")
      }
    }
  }
}

/** A language client that ignores everything the server sends it. */
class SilentClient extends IdeLanguageClient {
  override def requestIdentifier(pos: Position): CompletableFuture[GetIdentifierResponse] = CompletableFuture.failedFuture(new UnsupportedOperationException())
  override def requestRange(range: Range): CompletableFuture[GetRangeResponse] = CompletableFuture.failedFuture(new UnsupportedOperationException())
  override def requestVprFileEndings(): CompletableFuture[GetViperFileEndingsResponse] = CompletableFuture.completedFuture(GetViperFileEndingsResponse(Array(".vpr", ".sil")))
  override def requestSetupProject(param: SetupProjectParams): CompletableFuture[Unit] = CompletableFuture.completedFuture(())
  override def notifyLog(param: LogParams): Unit = {}
  override def notifyHint(param: HintMessage): Unit = {}
  override def notifyUnhandledViperServerMessage(params: UnhandledViperServerMessageTypeParams): Unit = {}
  override def notifyVerificationNotStarted(params: VerificationNotStartedParams): Unit = {}
  override def notifyStateChanged(params: StateChangeParams): Unit = {}
  override def telemetryEvent(`object`: Any): Unit = {}
  override def publishDiagnostics(diagnostics: PublishDiagnosticsParams): Unit = {}
  override def showMessage(messageParams: MessageParams): Unit = {}
  override def showMessageRequest(requestParams: ShowMessageRequestParams): CompletableFuture[MessageActionItem] = CompletableFuture.failedFuture(new UnsupportedOperationException())
  override def logMessage(message: MessageParams): Unit = {}
  // The defaults of these throw, but the server sends them whenever the results of a file change.
  override def refreshSemanticTokens(): CompletableFuture[Void] = CompletableFuture.completedFuture(null)
  override def refreshCodeLenses(): CompletableFuture[Void] = CompletableFuture.completedFuture(null)
  override def refreshInlayHints(): CompletableFuture[Void] = CompletableFuture.completedFuture(null)
  override def refreshInlineValues(): CompletableFuture[Void] = CompletableFuture.completedFuture(null)
  override def refreshDiagnostics(): CompletableFuture[Void] = CompletableFuture.completedFuture(null)
}

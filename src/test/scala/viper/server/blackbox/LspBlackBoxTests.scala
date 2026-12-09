// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.nio.file.{Files, Path}

import org.eclipse.lsp4j.TextEdit
import org.scalatest.Outcome

import scala.collection.mutable.ArrayBuffer

/** Tests of the LSP mode that know nothing about the server's code. Each server under test is a
  * process of its own, started the way the Viper IDE starts it, and [[LspClient]] plays the IDE:
  * it opens, edits and closes files, asks for verifications, and keeps what the server sends.
  *
  * The comment above a test says why the server has to behave so: what the Viper IDE's extension
  * relies on, or a rule of the frontend. The words they use: a *run* is a `Verify` that has not
  * been answered, and it is *outstanding* until its `Ready` or `VerificationNotStarted` is sent.
  * A *root* is an open file that no open file imports, a *leaf* one that an open root imports,
  * and a root's *project* is the files it imports. The *record* of a root is what its last parse
  * has found: the errors, and what the features (outline, hover and so on) are answered from.
  *
  * A state that lasts for a while is built from what a client can do. A parse that takes seconds
  * ([[slowToParse]]) is running from the open or the edit that the server has just read: every
  * open root is parsed without a request, and the server reads its messages in order,
  * so what the test sends next arrives during that parse. A verification that does not end
  * ([[endless]]) is running once its first method is reported. Whether something waited is told
  * from the order of what the server sent, not from the clock.
  *
  * A test leaves its server without a run and without a parse, so that the next one starts from
  * rest: no two parses overlap, and a parse that an earlier test left running would
  * stand in front of the parses of the next one.
  */
class LspBlackBoxTests extends BlackBoxSuite {

  import LspClient._

  /** The options of the servers here: as the IDE starts a server, plus room. A server with
    * default options has a test of its own below. */
  private val roomy = Seq("--maximumActiveJobs", "1000")

  private var server: ServerProcess = _
  private var ide: LspClient = _
  /** a second server and its IDE */
  private var server2: ServerProcess = _
  private var ide2: LspClient = _

  private val verifying = "method m(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n"
  private val failing = verifying.replace("y == x", "y == x + 1")
  /** a syntax error: the file has no tree */
  private val misspelt = verifying.replace("returns (y: Int)", "returns (y: Int")
  /** a type error: the file has a tree and no program */
  private val mistyped = "method m() {\n  var x: Int := true\n}\n"
  /** a text that a Format Document changes */
  private val unformatted = "method   later(a: Int)   returns (b: Int)\n{\n      b := a\n}\n"
  /** a consistency error: it is neither a syntax error nor a type error, and the file has no program */
  private val inconsistent = "method two() returns (a: Int, b: Int)\nmethod m() {\n  var x: Int\n  x, x := two()\n}\n"
  /** [[endless]] with a first method that fails: its error is reported while the second one is still being verified */
  private val failsThenEndless = endless.replace("ensures y == x", "ensures y == x + 1")
  /** `f` is declared at 0:9 and used at 4:7, in a call whose argument is at 4:9 */
  private val outlined = "function f(x: Int): Int { x + 1 }\n\nmethod m(a: Int) returns (b: Int)\n{\n  b := f(a)\n}\n"
  /** a file `lib.vpr` and a file that imports it */
  private val library = "function f(): Int { 1 }\n"
  private val importing = "import \"lib.vpr\"\nmethod m() {\n  assert f() == 1\n}\n"

  override def beforeAll(): Unit = {
    super.beforeAll()
    server = startServer("main", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
    server2 = startServer("second", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
    ide = connect(server)
    ide2 = connect(server2)
    // the first parse and the first verification of a JVM take seconds; no test should wait for them
    Seq(ide, ide2).foreach { client =>
      val file = write(s"warm-up-${client.hashCode}/warm_up.vpr", verifying)
      client.open(file, verifying)
      parsed(client, file, timeoutMs = 180000)
      val from = client.mark
      client.verify(file)
      verdictOf(client, file, from, timeoutMs = 180000) shouldBe "Success"
      client.awaitQuiet()
    }
    // The tests with [[slowToParse]] send their next messages while that text is being parsed.
    // That holds if its parse takes far longer than a message takes to arrive.
    val slow = slowToParse(9, verifying)
    val file = write("premise/slow.vpr", slow)
    val start = System.currentTimeMillis()
    ide.open(file, slow)
    parsed(ide, file)
    val took = System.currentTimeMillis() - start
    withClue(s"the parse of a text of `slowToParse(9, ...)` took $took ms: ") { took should be >= 1000L }
    ide.close(file)
    ide.awaitQuiet()
  }

  override def afterAll(): Unit = {
    Seq(ide, ide2).foreach(client => Option(client).foreach(_.close()))
    super.afterAll()
  }

  /** A test that fails can leave a run behind, and then every `Verify` of the tests after it
    * would be refused, because there is one run at a time. So after a failure the two shared
    * servers are asked to stop, which ends a run whichever file the stop names. */
  override protected def withFixture(test: NoArgTest): Outcome = {
    val outcome = super.withFixture(test)
    if (!outcome.isSucceeded) Seq(ide, ide2).foreach { client =>
      try withoutRun(client, dir.resolve("no-file.vpr")) catch { case _: AssertionError | _: Exception => }
    }
    outcome
  }

  // ---------------------------------------------------------------------------------------------
  // helpers

  private def connect(server: ServerProcess): LspClient = {
    val client = new LspClient(server.port)
    client.initialize()
    client
  }

  /** a file of its own project: every test gets a directory of its own */
  private def project(name: String, text: String): Path = write(s"${name.replace(' ', '-')}/$name.vpr", text)

  /** Waits until the server's record of `file` is of the text that the file has now: a request
    * for the outline is answered then, and not before. */
  private def parsed(client: LspClient, file: Path, timeoutMs: Long = 120000): Unit = {
    client.symbolNames(file, timeoutMs)
    ()
  }

  /** opens a file, waits until it is parsed, and until the server has nothing more to say about that */
  private def open(client: LspClient, file: Path): Unit = {
    client.open(file, Files.readString(file))
    parsed(client, file)
    client.awaitQuiet()
  }

  /** replaces the text of a file, waits until the new text is parsed, and until the server has nothing more to say about that */
  private def edit(client: LspClient, file: Path, text: String): Unit = {
    client.edit(file, text)
    parsed(client, file)
    client.awaitQuiet()
  }

  /** the verdict that answers the `Verify` of `file`; fails if the server says instead that the
    * verification was not started */
  private def verdictOf(client: LspClient, file: Path, from: Int, timeoutMs: Long = 60000): String =
    client.await(s"the answer to the Verify of ${file.getFileName}", from, timeoutMs) {
      case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s.success
      case NotStarted(_, uri) if uri == uriOf(file) => fail(s"the verification of ${file.getFileName} was not started")
    }

  /** the first publication for `file` since `from` with a diagnostic that contains `text`, and its place; waits for it */
  private def publication(client: LspClient, file: Path, from: Int, text: String, timeoutMs: Long = 60000): (Int, Diagnostics) = {
    val pick: PartialFunction[Received, Diagnostics] = {
      case d: Diagnostics if d.uri == uriOf(file) && d.messages.exists(_.contains(text)) => d
    }
    val what = s"a diagnostic for ${file.getFileName} with `$text`"
    (client.placeOf(what, from, timeoutMs)(pick), client.await(what, from, timeoutMs)(pick))
  }

  /** a diagnostic of `file` that contains `text`; waits for it */
  private def diagnosticOf(client: LspClient, file: Path, from: Int, text: String): String =
    publication(client, file, from, text)._2.messages.find(_.contains(text)).get

  /** the line, counted from 0, at which the diagnostic of `published` starts that contains `text` */
  private def lineOf(published: Diagnostics, text: String): Int =
    published.items.find(_.getMessage.contains(text)).map(_.getRange.getStart.getLine)
      .getOrElse(fail(s"no diagnostic with `$text` in $published"))

  /** checks that a diagnostic of `file` with `text` was published before the answer to its `Verify` */
  private def diagnosticBeforeAnswer(client: LspClient, file: Path, from: Int, text: String): Unit = {
    val beforeAnswer = client.events(from).takeWhile { case s: StateChange => !(s.isResult && s.uri.contains(uriOf(file))); case _ => true }
    withClue(s"before the answer came:\n${beforeAnswer.map("  " + _).mkString("\n")}\n") {
      beforeAnswer.exists { case d: Diagnostics => d.uri == uriOf(file) && d.messages.exists(_.contains(text)); case _ => false } shouldBe true
    }
  }

  /** the verdicts of all answers that `file` has got since `from` */
  private def answersOf(client: LspClient, file: Path, from: Int): Seq[String] =
    client.events(from).collect { case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s.success }

  /** Everything since `from` and before the place `until` that answers a `Verify` in the eyes of
    * the extension: a `Ready`, completed or not and whichever file it names, and a
    * `VerificationNotStarted`. The extension matches answers by their order, not by a file. */
  private def runAnswers(client: LspClient, from: Int, until: Int): Seq[Received] =
    client.events(from).take(until - from).collect {
      case s: StateChange if s.state == "Ready" => s
      case n: NotStarted => n
    }

  /** every publication of diagnostics for `file` since `from` */
  private def publishedFor(client: LspClient, file: Path, from: Int): Seq[Diagnostics] =
    client.events(from).collect { case d: Diagnostics if d.uri == uriOf(file) => d }

  /** the diagnostics the IDE shows for `file`: the last ones the server has published */
  private def shownDiagnostics(client: LspClient, file: Path): Seq[String] =
    publishedFor(client, file, 0).lastOption.map(_.messages).getOrElse(Seq.empty)

  /** what the server has told the IDE since `from` about the project of the root `root`: the
    * files it pins to it, once for each `SetupProject`. A parse of a root that returns sends
    * one, so this also counts those parses. */
  private def setupsOf(client: LspClient, root: Path, from: Int): Seq[Seq[String]] =
    client.events(from).collect { case p: SetupProject if p.root == uriOf(root) => p.others }

  /** waits until the backend runs for a `Verify` of [[endless]]: its first method is verified */
  private def backendRuns(client: LspClient, from: Int, timeoutMs: Long = 60000): Unit =
    client.await("the progress of the verification", from, timeoutMs) {
      case s: StateChange if s.state == "VerificationRunning" && s.progress > 0 => s
    }

  /** the place of the `Ready` marked "not completed" that ends the run of `file`; waits for it */
  private def placeOfStopped(client: LspClient, file: Path, from: Int): Int =
    client.placeOf(s"the notice that ${file.getFileName} is no longer verified", from) {
      case s: StateChange if s.state == "Ready" && s.verificationCompleted == 0.0 && s.uri.contains(uriOf(file)) => s
    }

  /** Leaves the server of `client` without a run, whichever state it is in: a stop ends a run
    * that is outstanding, and it is answered with a `Ready` if there is none. For the end of a
    * test that does not say what became of its run. */
  private def withoutRun(client: LspClient, file: Path): Unit = {
    val from = client.mark
    client.stop(file)
    client.await("the `Ready` after the stop", from) { case s: StateChange if s.state == "Ready" => s }
    client.awaitQuiet()
  }

  /** the text that a Format Document makes of `text`: the edits of its answer, made to `text` */
  private def formatted(request: Pending[Seq[TextEdit]], text: String, timeoutMs: Long = 60000): String = {
    val edits = request.get(timeoutMs)
    withClue("the edits that the Format Document was answered with: ") { edits should not be empty }
    applied(text, edits)
  }

  /** a `Verify` of the stress test: its file, the place in what the server had sent when it left, and how many stops were sent for it */
  private final class Asked(val file: Path, val at: Int) {
    var stops = 0
  }

  // ---------------------------------------------------------------------------------------------

  "A ViperServer in LSP mode" when {

    "the IDE sends `Verify`" should {

      // a run: its parse returns a program, the verification runs, and its end is answered with `Ready` and the verdict
      "answer `Success` for a file that verifies, and leave it without diagnostics" in {
        val file = project("verifies", verifying)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      // the extension counts the diagnostics that are there when `Ready` arrives, so the errors come first
      "answer `VerificationFailed` for a file that does not verify, and publish the error before the answer" in {
        val file = project("fails", failing)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        diagnosticBeforeAnswer(ide, file, from, "Postcondition of m might not hold")
        ide.awaitQuiet()
        shownDiagnostics(ide, file).size shouldBe 1
      }

      // Without a program the run ends with the verdict of its parse. The error is published by the parse that
      // follows the open, and again by the parse of the run, before the `Ready`.
      "answer `ParsingFailed` for a file with a syntax error, and publish the error" in {
        val file = project("syntax error", "method m( {\n")
        val from = ide.mark
        open(ide, file)
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "ParsingFailed"
        diagnosticBeforeAnswer(ide, file, from, "Parse error")
      }

      // without a program the run ends with the verdict of its parse, after the errors of that parse
      "answer `TypecheckingFailed` for a file with a type error, and publish the error" in {
        val file = project("type error", mistyped)
        val from = ide.mark
        open(ide, file)
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
        diagnosticBeforeAnswer(ide, file, from, "incompatible type")
      }

      // a consistency error is found after type checking: no program, so the verdict is that of the parse, after its errors
      "answer `TypecheckingFailed` for a file with a consistency error, and publish the error" in {
        val file = project("consistency error", inconsistent)
        val from = ide.mark
        open(ide, file)
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
        diagnosticBeforeAnswer(ide, file, from, "Consistency error")
      }

      // the verdict is that of the run's own parse, whatever an earlier parse of the file has found
      "answer `TypecheckingFailed` for a consistency error that an edit has introduced" in {
        val file = project("consistency error by edit", verifying)
        open(ide, file)
        var from = ide.mark
        edit(ide, file, inconsistent)
        diagnosticOf(ide, file, from, "Consistency error")
        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
      }

      // the server has the text from the open and the changes; it does not use the text that a `Verify` carries
      "verify the text that it has of the file, not the text that the `Verify` carries" in {
        val file = project("carried text", failing)
        open(ide, file)
        val from = ide.mark
        ide.verify(file, text = Some(verifying))
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        ide.awaitQuiet()
        answersOf(ide, file, from) shouldBe Seq("VerificationFailed")
      }

      // a run parses its input itself, also when the record or a running parse is of the same texts
      "parse the text of the file for the `Verify`, also when the record is of that text" in {
        val file = project("parsed for the run", verifying)
        val before = ide.mark
        open(ide, file)
        // a parse that returns tells the IDE the project of its root, as the one after the open has
        setupsOf(ide, file, before) should not be empty
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        // the parse of the run, and none after it: its record is of the current text
        setupsOf(ide, file, from).size shouldBe 1
      }

      // the errors of a parse are replaced by those of the next parse and not cleared ahead, also by the parse of a run
      "leave the errors of the last parse until the parse of the `Verify` has returned, and show them once" in {
        val file = project("error parsed again", mistyped)
        val before = ide.mark
        open(ide, file)
        diagnosticOf(ide, file, before, "incompatible type")
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
        ide.awaitQuiet()
        withClue(s"published since the `Verify`:\n${publishedFor(ide, file, from).map("  " + _).mkString("\n")}\n") {
          publishedFor(ide, file, from).filter(_.items.size != 1) shouldBe empty
        }
      }

      // a parse that could not be started is handled like one that threw, with the reason as its error
      "publish why a file could not be parsed, and answer the requests that wait for its parse" in {
        // the editor has a text for it, and it is not on disk
        val file = dir.resolve("not-on-disk").resolve("not on disk.vpr")
        Files.createDirectories(file.getParent)
        val from = ide.mark
        ide.open(file, verifying)
        val symbols = ide.symbolsRequest(file)
        diagnosticOf(ide, file, from, "could not be parsed")
        symbols.get()
        ide.awaitQuiet()
        // the next change is tried again, and not before
        publishedFor(ide, file, from).size shouldBe 1
        ide.close(file)
        ide.awaitQuiet()
      }

      // every `Verify` is answered: with `VerificationNotStarted` when a job cannot be started
      "say that the verification was not started when the file is no longer on disk, and leave its diagnostics" in {
        val file = project("gone from disk", mistyped)
        open(ide2, file)
        var from = ide2.mark
        ide2.verify(file)
        verdictOf(ide2, file, from) shouldBe "TypecheckingFailed"
        diagnosticOf(ide2, file, from, "incompatible type")
        ide2.awaitQuiet()

        Files.delete(file)
        from = ide2.mark
        ide2.verify(file)
        ide2.await("the refusal", from, timeoutMs = 10000) { case n: NotStarted if n.uri == uriOf(file) => n }
        ide2.awaitQuiet()
        answersOf(ide2, file, from) shouldBe empty
        shownDiagnostics(ide2, file).exists(_.contains("incompatible type")) shouldBe true
        ide2.close(file)
        ide2.awaitQuiet()
      }

      // every `Verify` is answered: the extension waits for a `Ready` or a `VerificationNotStarted`
      "say that the verification was not started for a file that is not open" in {
        val file = project("not open", verifying)
        var from = ide.mark
        ide.verify(file)
        ide.await("the refusal", from) { case n: NotStarted if n.uri == uriOf(file) => n }

        // also for a file that an open root imports: whether the file is open is checked first
        val lib = write("not-open-import/lib.vpr", library)
        val root = write("not-open-import/root.vpr", importing)
        open(ide, root)
        from = ide.mark
        ide.verify(lib)
        ide.await("the refusal", from) { case n: NotStarted if n.uri == uriOf(lib) => n }
        ide.awaitQuiet()
        runAnswers(ide, from, ide.mark).size shouldBe 1
        setupsOf(ide, root, from) shouldBe empty
      }
    }

    "a file is open" should {

      // every open root gets a parse of its current text; no request is needed for it
      "parse it without being asked, and publish its errors" in {
        val file = project("only opened", mistyped)
        val from = ide.mark
        ide.open(file, mistyped)
        diagnosticOf(ide, file, from, "incompatible type")
        ide.awaitQuiet()
        // an open is parsed and not verified
        runAnswers(ide, from, ide.mark) shouldBe empty
      }

      // a request is about the text that was current when it arrived: the first one after an open or an edit
      // waits for the parse of that text
      "answer requests for its symbols and for a definition from the parse of its text, also right after an open and an edit" in {
        val file = project("symbols", outlined)
        ide.open(file, outlined)
        ide.symbolNames(file) shouldBe Seq("f", "x", "m", "a", "b")
        // the use of `f` in the body of `m`:
        ide.definitionsAt(file, line = 4, character = 7) shouldBe Seq((uriOf(file), 0))

        ide.edit(file, "// one line more\n" + outlined.replace("function f(", "function g(").replace("f(a)", "g(a)"))
        ide.symbolNames(file) shouldBe Seq("g", "x", "m", "a", "b")
        ide.definitionsAt(file, line = 5, character = 7) shouldBe Seq((uriOf(file), 1))
        ide.awaitQuiet()
      }

      // a request that arrives when the record is of the current text is answered from it at once
      "answer every kind of request from the record of its text" in {
        val file = project("every kind", outlined)
        open(ide, file)
        ide.hoverRequest(file, 4, 7).get() should not be empty
        ide.referencesRequest(file, 0, 9).get() should contain ((uriOf(file), 4))
        ide.highlightsRequest(file, 0, 9).get() should contain (4)
        ide.semanticTokensRequest(file).get() should not be empty
        // the argument `a` of the call is shown with the name of the parameter
        ide.inlayHintsRequest(file).get() should contain ("x:")
        ide.foldingRequest(file).get() should not be empty
        ide.prepareRenameRequest(file, 0, 9).get() shouldBe true
        ide.renameRequest(file, 0, 9, "g").get().keySet shouldBe Set(uriOf(file))
        ide.completionRequest(file, 4, 7).get() should not be empty
        // what these say about this text is not looked at; they are answered
        Seq[Pending[_]](ide.signatureHelpRequest(file, 4, 9), ide.codeLensRequest(file), ide.linksRequest(file)).foreach(_.get())
      }

      // VS Code sends it, and the server has no code actions to offer
      "answer a request for code actions with an empty list, also while its text is being parsed" in {
        val file = project("code action", verifying)
        open(ide, file)
        ide.codeActionRequest(file, 0).get() shouldBe Some(0)

        val from = ide.mark
        ide.edit(file, slowToParse(9, mistyped)) // parsed for seconds; its error tells when the parse has returned
        val request = ide.codeActionRequest(file, 0)
        request.get() shouldBe Some(0)
        ide.placeOfAnswer(request) should be < publication(ide, file, from, "incompatible type", timeoutMs = 120000)._1
        parsed(ide, file)
        ide.awaitQuiet()
      }

      // Format Document parses the text as the editor has it, without expanding macros
      "format the text that the editor has, not the file on disk, and leave its macros as they are" in {
        val file = project("formatted", "method onDisk(x: Int) returns (y: Int)\n{\n  y := x\n}\n")
        open(ide, file)
        val unsaved = "define twice(e) (e + e)\n\nmethod   inEditor(a: Int)   returns (b: Int)\n{\n      b := twice(a)\n}\n"
        edit(ide, file, unsaved)
        val text = formatted(ide.formatRequest(file), unsaved)
        text should include ("inEditor")
        text should not include "onDisk"
        text should include ("define")
        text should include ("twice(a)")
      }

      // a root's record is kept and shown when the text has moved on, until a parse replaces it; a parse that finds
      // a syntax error has no tree to replace it from
      "keep what the last parse has found for its features when a syntax error is typed, and its project" in {
        val file = project("kept", outlined)
        val before = ide.mark
        open(ide, file)
        setupsOf(ide, file, before) should not be empty
        val from = ide.mark
        ide.append(file, "method broken( {\n")
        diagnosticOf(ide, file, from, "Parse error")
        // answered when the text with the error is parsed, from what the parse before it has found
        ide.symbolNames(file) shouldBe Seq("f", "x", "m", "a", "b")
        ide.definitionsAt(file, line = 4, character = 7) shouldBe Seq((uriOf(file), 0))
        ide.awaitQuiet()
        // this parse stopped at an earlier phase than the one before it: no `SetupProject`
        setupsOf(ide, file, from) shouldBe empty
      }
    }

    "the text of an open file changes" should {

      // every open root gets a parse of its current text, and the errors of a parse replace those of the last one
      "publish a syntax error that is typed into it, and take it back when the error is corrected, without `Verify`" in {
        val file = project("typing", verifying)
        open(ide, file)
        shownDiagnostics(ide, file) shouldBe empty

        val from = ide.mark
        edit(ide, file, misspelt)
        shownDiagnostics(ide, file).size shouldBe 1
        shownDiagnostics(ide, file).head should include("Parse error")

        edit(ide, file, verifying)
        shownDiagnostics(ide, file) shouldBe empty
        // an edit is parsed and not verified:
        runAnswers(ide, from, ide.mark) shouldBe empty
      }

      // the errors of a parse are replaced by those of the next parse, and not cleared ahead
      "leave the errors of the last parse until the next parse has returned, and then show the errors of that one" in {
        val file = project("not wiped", mistyped)
        val before = ide.mark
        open(ide, file)
        diagnosticOf(ide, file, before, "incompatible type")

        val from = ide.mark
        // typed behind the error: a text whose parse takes seconds and finds a second error
        ide.append(file, slowToParse(9, "method n() {\n  var z: Int := true\n}\n"))
        parsed(ide, file)
        ide.awaitQuiet()
        withClue(s"published since the edit:\n${publishedFor(ide, file, from).map("  " + _).mkString("\n")}\n") {
          publishedFor(ide, file, from).filter(_.items.isEmpty) shouldBe empty
        }
        shownDiagnostics(ide, file).size shouldBe 2

        edit(ide, file, verifying)
        shownDiagnostics(ide, file) shouldBe empty
      }

      // the errors of a verification stay until the next run begins, and they follow the edits
      "keep the errors of the last verification over an edit and its parse, moved with the edit" in {
        val file = project("moved", "// a comment\n" + failing)
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        ide.awaitQuiet()
        val line = lineOf(publication(ide, file, from, "Postcondition of m might not hold")._2, "Postcondition of m might not hold")

        from = ide.mark
        // three lines in front of everything, with an error that the parse publishes
        ide.insert(file, 0, 0, "method added() {\n  var x: Int := true\n}\n")
        val both = publication(ide, file, from, "incompatible type")._2
        lineOf(both, "Postcondition of m might not hold") shouldBe line + 3
        parsed(ide, file)
        ide.awaitQuiet()
        withClue(s"published since the edit:\n${publishedFor(ide, file, from).map("  " + _).mkString("\n")}\n") {
          publishedFor(ide, file, from).filterNot(_.messages.exists(_.contains("Postcondition of m might not hold"))) shouldBe empty
        }
      }

      // a result that arrives after an edit is at the positions of its own text
      "publish the errors of a parse at the positions of the text that was parsed, when the text has moved on" in {
        val file = project("own positions", verifying)
        open(ide, file)
        val text = slowToParse(9, mistyped)
        val line = text.split("\n").indexWhere(_.contains(":= true"))
        val from = ide.mark
        ide.edit(file, text) // parsed for seconds
        ide.insert(file, 0, 0, "// one line more\n")
        val (place, ofParsedText) = publication(ide, file, from, "incompatible type", timeoutMs = 120000)
        lineOf(ofParsedText, "incompatible type") shouldBe line
        // then the text with the line more is parsed
        val (_, ofCurrentText) = publication(ide, file, place + 1, "incompatible type", timeoutMs = 120000)
        lineOf(ofCurrentText, "incompatible type") shouldBe line + 1
        parsed(ide, file)
        ide.awaitQuiet()
      }

      // when a parse is over, the text that is current then is parsed; the texts in between never are
      "parse the current text when a parse is over, and none of the texts in between" in {
        val file = project("texts in between", verifying)
        open(ide, file)
        val from = ide.mark
        ide.edit(file, slowToParse(9, verifying)) // parsed for seconds, and the two edits arrive meanwhile
        ide.edit(file, mistyped + mistyped.replace("m()", "n()")) // two errors
        ide.edit(file, mistyped) // one error
        parsed(ide, file)
        ide.awaitQuiet()
        shownDiagnostics(ide, file).size shouldBe 1
        withClue(s"published since the edits:\n${publishedFor(ide, file, from).map("  " + _).mkString("\n")}\n") {
          publishedFor(ide, file, from).filter(_.items.size > 1) shouldBe empty
        }
      }

      // VS Code asks again by itself only for a file that was edited, so the server asks it to when a parse has
      // stored its data
      "ask the IDE once to fetch highlighting, inlay hints and code lenses again when a parse has returned" in {
        val file = project("refresh", outlined)
        open(ide, file)
        val from = ide.mark
        ide.append(file, "\nmethod added(c: Int)\n{\n}\n")
        parsed(ide, file)
        ide.awaitQuiet(quietMs = 1500)
        ide.events(from).collect { case r: ServerRequest if r.method.endsWith("/refresh") => r.method }.sorted shouldBe
          Seq("workspace/codeLens/refresh", "workspace/inlayHint/refresh", "workspace/semanticTokens/refresh")
      }
    }

    "a file is being parsed" should {

      // a run parses its input itself: a running parse is asked to cancel, also when it is of the same text, and
      // a parse that ends after a cancel sends nothing
      "ask the parse of the same text to cancel for a `Verify`, and use nothing of it" in {
        val text = slowToParse(9, failing)
        val file = project("parsed for its run", text)
        val from = ide.mark
        ide.open(file, text)
        ide.verify(file)
        verdictOf(ide, file, from, timeoutMs = 120000) shouldBe "VerificationFailed"
        diagnosticBeforeAnswer(ide, file, from, "Postcondition of m might not hold")
        parsed(ide, file)
        ide.awaitQuiet()
        answersOf(ide, file, from) shouldBe Seq("VerificationFailed")
        // one parse of the file has returned, which is the run's: each tells the IDE the project of its root
        setupsOf(ide, file, from).size shouldBe 1
      }

      // a run's parse comes first: the running parse is asked to cancel, changes nothing and sends nothing, and
      // its root is parsed again when the run's parse is over
      "parse another file for its `Verify` first, and the file that was being parsed again afterwards" in {
        val text = slowToParse(9, mistyped)
        val beingParsed = project("parsed again", text)
        val verified = project("verified meanwhile", mistyped)
        val from = ide.mark
        ide.open(beingParsed, text) // parsed for seconds
        ide.open(verified, mistyped) // no parse of it can start
        ide.verify(verified)
        verdictOf(ide, verified, from, timeoutMs = 120000) shouldBe "TypecheckingFailed"
        diagnosticBeforeAnswer(ide, verified, from, "incompatible type")
        // the errors of the first file come from a parse that returned, which is the one after the run's
        val forRun = publication(ide, verified, from, "incompatible type")._1
        val again = publication(ide, beingParsed, from, "incompatible type", timeoutMs = 120000)._1
        forRun should be < again
        parsed(ide, beingParsed)
        ide.awaitQuiet()
        answersOf(ide, verified, from) shouldBe Seq("TypecheckingFailed")
      }

      // a run is of the texts as they were when its `Verify` arrived; a change does not touch it
      "verify the text as it was when the `Verify` arrived, when an edit follows while the run waits for its parse" in {
        val text = slowToParse(9, failing)
        val file = project("edited while parsed", text)
        var from = ide.mark
        ide.open(file, text)
        ide.verify(file)
        ide.edit(file, verifying)
        verdictOf(ide, file, from, timeoutMs = 120000) shouldBe "VerificationFailed"
        diagnosticBeforeAnswer(ide, file, from, "Postcondition of m might not hold")
        parsed(ide, file)
        ide.awaitQuiet()
        answersOf(ide, file, from) shouldBe Seq("VerificationFailed")

        // the next run is of the text of the edit
        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      // A request waits until the record is of the text that was current when it arrived. Completion and signature
      // help do not wait: typing triggers them, and the positions in the record follow the edits.
      "hold requests back until the text they arrived for is parsed, and answer completion and signature help at once" in {
        val file = project("waiting requests", outlined)
        open(ide, file)
        val from = ide.mark
        // typed behind the rest: a text whose parse takes seconds, with an error that tells when the parse has returned
        ide.append(file, slowToParse(9, "method late() {\n  var x: Int := true\n}\n"))
        val waiting = Seq[Pending[_]](
          ide.symbolsRequest(file), ide.definitionRequest(file, 4, 7), ide.hoverRequest(file, 4, 7),
          ide.highlightsRequest(file, 0, 9), ide.referencesRequest(file, 0, 9), ide.semanticTokensRequest(file),
          ide.inlayHintsRequest(file), ide.codeLensRequest(file), ide.foldingRequest(file), ide.linksRequest(file),
          ide.prepareRenameRequest(file, 0, 9), ide.renameRequest(file, 0, 9, "g"))
        val atOnce = Seq[Pending[_]](ide.completionRequest(file, 4, 7), ide.signatureHelpRequest(file, 4, 9))
        atOnce.foreach(_.get())
        withClue("answered although the text they arrived for is still being parsed: ") {
          waiting.filter(_.isAnswered).map(_.what) shouldBe empty
        }
        val parseReturned = publication(ide, file, from, "incompatible type", timeoutMs = 120000)._1
        atOnce.foreach(request => withClue(s"${request.what}: ") { ide.placeOfAnswer(request) should be < parseReturned })
        waiting.foreach(request => withClue(s"${request.what}: ") { ide.placeOfAnswer(request) should be > parseReturned })
        ide.awaitQuiet()
      }

      // a parse that returns answers the requests that arrived for its text, or for an older one
      "answer a request that arrives while its text is being parsed from that parse, also when the text has moved on meanwhile" in {
        val file = project("moved on while parsed", verifying)
        open(ide, file)
        val from = ide.mark
        ide.edit(file, slowToParse(9, "method first() {\n}\n")) // parsed for seconds
        val early = ide.symbolsRequest(file)
        ide.append(file, "method second() {\n}\n")
        val late = ide.symbolsRequest(file)
        // a parse without errors that has returned sends the project when its record is replaced
        val firstParse = ide.placeOf("the project of the first text", from, timeoutMs = 120000) {
          case p: SetupProject if p.root == uriOf(file) => p
        }
        val secondParse = ide.placeOf("the project of the second text", firstParse + 1, timeoutMs = 120000) {
          case p: SetupProject if p.root == uriOf(file) => p
        }
        // each is answered from the record of the parse that it waited for
        early.get(120000) should contain ("first")
        early.get() should not contain ("second")
        late.get(120000) should contain ("second")
        ide.placeOfAnswer(early) should be > firstParse
        ide.placeOfAnswer(early) should be < secondParse
        ide.placeOfAnswer(late) should be > secondParse
        ide.awaitQuiet()
      }

      // the same for a request that waited before the parse of its root could start
      "answer a request that waited when a parse started from that parse, also when the text has moved on meanwhile" in {
        val file = project("moved on", verifying)
        open(ide, file)
        val slow = slowToParse(9, verifying)
        val busy = project("moved on busy", slow)
        val from = ide.mark
        ide.open(busy, slow) // parsed for seconds: no parse of the file can start
        ide.edit(file, slowToParse(9, "method first() {\n}\n"))
        val early = ide.symbolsRequest(file)
        // the parse of the file starts when the other one is over, and takes seconds
        ide.await("the start of the parse of the file", from, timeoutMs = 120000) {
          case s: StateChange if s.state == "ConstructingAst" && s.filename.contains(file.getFileName.toString) => s
        }
        ide.append(file, "method second() {\n}\n")
        val late = ide.symbolsRequest(file)
        // a parse without errors that has returned sends the project when its record is replaced
        val firstParse = ide.placeOf("the project of the first text", from, timeoutMs = 120000) {
          case p: SetupProject if p.root == uriOf(file) => p
        }
        val secondParse = ide.placeOf("the project of the second text", firstParse + 1, timeoutMs = 120000) {
          case p: SetupProject if p.root == uriOf(file) => p
        }
        // each is answered from the record of the parse that it waited for
        early.get(120000) should contain ("first")
        early.get() should not contain ("second")
        late.get(120000) should contain ("second")
        ide.placeOfAnswer(early) should be > firstParse
        ide.placeOfAnswer(early) should be < secondParse
        ide.placeOfAnswer(late) should be > secondParse
        parsed(ide, busy)
        ide.awaitQuiet()
      }

      // the parse of a Format Document comes before a parse that no run waits for, as the parse of a run does
      "let a Format Document come before a parse that only keeps a record current: that parse is cancelled, and started again afterwards" in {
        val toFormat = project("formatted first", unformatted)
        open(ide, toFormat)
        val slow = slowToParse(9, mistyped)
        val busy = project("formatted first busy", slow)
        val from = ide.mark
        ide.open(busy, slow) // parsed for seconds; its error tells when a parse of it has returned
        val format = ide.formatRequest(toFormat)
        formatted(format, unformatted, timeoutMs = 120000) should include ("method later(a: Int)")
        // nothing of the cancelled parse is used: the error comes from the parse that was started afterwards
        val parseReturned = publication(ide, busy, from, "incompatible type", timeoutMs = 120000)._1
        ide.placeOfAnswer(format) should be < parseReturned
        parsed(ide, busy)
        ide.awaitQuiet()
      }

      // a Format Document gives way to a run: it is not made to wait behind the run's parse
      "answer a Format Document with no edits while a run waits for a parse" in {
        val toFormat = project("not formatted", unformatted)
        open(ide, toFormat)
        val slow = slowToParse(9, mistyped)
        val busy = project("not formatted busy", slow)
        val from = ide.mark
        ide.open(busy, slow) // parsed for seconds
        ide.verify(busy) // its run waits for a parse
        val format = ide.formatRequest(toFormat)
        format.get() shouldBe empty
        val parseReturned = publication(ide, busy, from, "incompatible type", timeoutMs = 120000)._1
        ide.placeOfAnswer(format) should be < parseReturned
        verdictOf(ide, busy, from, timeoutMs = 120000) shouldBe "TypecheckingFailed"
        ide.awaitQuiet()
      }

      // one Format Document waits at a time; another one is answered with no edits
      "answer a Format Document with no edits while another one has not been answered" in {
        val toFormat = project("formatted once", unformatted)
        open(ide, toFormat)
        val slow = slowToParse(9, verifying)
        val busy = project("formatted once busy", slow)
        ide.open(busy, slow) // parsed for seconds: it is asked to cancel, and the first Format Document waits until it is over
        val first = ide.formatRequest(toFormat)
        val second = ide.formatRequest(toFormat)
        second.get() shouldBe empty
        formatted(first, unformatted, timeoutMs = 120000) should include ("method later(a: Int)")
        ide.placeOfAnswer(second) should be < ide.placeOfAnswer(first)
        parsed(ide, busy)
        ide.awaitQuiet()
      }

      // a Format Document that waits gives way to a run that needs a parse
      "answer a Format Document that waits for a parse to be over with no edits when a `Verify` needs a parse" in {
        val toFormat = project("gave way", unformatted)
        open(ide, toFormat)
        val slow = slowToParse(9, verifying)
        val busy = project("gave way busy", slow)
        val toVerify = project("gave way verified", mistyped)
        val from = ide.mark
        ide.open(busy, slow) // parsed for seconds
        ide.open(toVerify, mistyped) // no parse of it can start, so its `Verify` needs one
        val format = ide.formatRequest(toFormat) // asks the parse to cancel and waits until it is over
        ide.verify(toVerify)
        format.get() shouldBe empty
        verdictOf(ide, toVerify, from, timeoutMs = 120000) shouldBe "TypecheckingFailed"
        // the parse of the run has returned when its error is published
        ide.placeOfAnswer(format) should be < publication(ide, toVerify, from, "incompatible type")._1
        parsed(ide, busy)
        ide.awaitQuiet()
      }

      // the parse of a Format Document cannot be cancelled
      "let a `Verify` that needs a parse wait until the parse of a Format Document is over" in {
        // a text that takes about a second to format
        val long = (0 until 1500).map(i => s"method   m$i(a: Int)   returns (b: Int)\n{\n      b := a\n}\n").mkString
        val toFormat = project("formatted meanwhile", long)
        open(ide, toFormat)
        val toVerify = project("formatted meanwhile verified", verifying)
        open(ide, toVerify)
        val from = ide.mark
        val format = ide.formatRequest(toFormat)
        ide.edit(toVerify, mistyped) // no parse of it can start, so its `Verify` needs one
        ide.verify(toVerify)
        formatted(format, long, timeoutMs = 120000) should include ("method m1499(a: Int)")
        verdictOf(ide, toVerify, from, timeoutMs = 120000) shouldBe "TypecheckingFailed"
        ide.placeOfAnswer(format) should be < publication(ide, toVerify, from, "incompatible type")._1
        ide.awaitQuiet()
      }

      // A stop ends a run that is only waiting at once. The extension takes a run as over at a `Ready` or a
      // `VerificationNotStarted`, not at the answer to its stop, so the `Ready` goes first.
      "end a run that waits for its parse on `StopVerification`: `Ready` not completed, then the answer, and no verification" in {
        // a verification of this program would not end, so that its verifier would still be there
        val text = slowToParse(9, endless)
        eventually("no verifier is left from the tests before", 10000)(!server2.runsSolver)
        val file = project("stopped while parsed", text)
        val from = ide2.mark
        ide2.open(file, text)
        ide2.verify(file)
        val stop = ide2.stopRequest(file)
        stop.get() shouldBe true
        placeOfStopped(ide2, file, from) should be < ide2.placeOfAnswer(stop)
        // the parse returns, and nothing is verified
        parsed(ide2, file)
        ide2.awaitQuiet(quietMs = 1500)
        server2.runsSolver shouldBe false
        runAnswers(ide2, from, ide2.mark).size shouldBe 1
      }

      // a stop leaves nothing behind: the next run parses its own input
      "give the verdict of a corrected text that is verified after a stop" in {
        // the first text has a type error, and nothing of its parse may reach the second run
        val text = slowToParse(9, mistyped)
        val file = project("corrected", text)
        var from = ide.mark
        ide.open(file, text)
        ide.verify(file)
        ide.stop(file) shouldBe Some(true)
        placeOfStopped(ide, file, from)

        ide.edit(file, verifying)
        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from, timeoutMs = 120000) shouldBe "Success"
        parsed(ide, file)
        ide.awaitQuiet()
        answersOf(ide, file, from) shouldBe Seq("Success")
        shownDiagnostics(ide, file) shouldBe empty
      }

      // a stop ends the run whichever file it names
      "end a run that waits for its parse on a `StopVerification` that names another file" in {
        // a verification of this program would not end, so that its verifier would still be there
        val text = slowToParse(9, endless)
        eventually("no verifier is left from the tests before", 10000)(!server2.runsSolver)
        val file = project("stopped by another name while parsed", text)
        val other = project("named in the stop while parsed", verifying)
        open(ide2, other)
        val from = ide2.mark
        ide2.open(file, text)
        ide2.verify(file)
        val stop = ide2.stopRequest(other)
        stop.get() shouldBe true
        // the `Ready` of a run names the file of its `Verify`
        placeOfStopped(ide2, file, from) should be < ide2.placeOfAnswer(stop)
        parsed(ide2, file)
        ide2.awaitQuiet(quietMs = 1500)
        server2.runsSolver shouldBe false
        runAnswers(ide2, from, ide2.mark).size shouldBe 1
      }

      // One run at a time: a `Verify` that arrives while a run is outstanding is refused, and it is answered. The
      // extension sends one when a `Ready` for another file has made it take its run as over.
      "refuse a `Verify` of another file while a run waits for its parse, and go on with that run" in {
        val text = slowToParse(9, failing)
        val file = project("goes on", text)
        val other = project("refused meanwhile", verifying)
        open(ide, other)
        val from = ide.mark
        ide.open(file, text)
        ide.verify(file)
        ide.verify(other)
        ide.await("the refusal", from) { case n: NotStarted if n.uri == uriOf(other) => n }
        verdictOf(ide, file, from, timeoutMs = 120000) shouldBe "VerificationFailed"
        parsed(ide, file)
        ide.awaitQuiet(quietMs = 1500)
        answersOf(ide, file, from) shouldBe Seq("VerificationFailed")
        answersOf(ide, other, from) shouldBe empty

        // the refusal has left nothing behind
        val again = ide.mark
        ide.verify(other)
        verdictOf(ide, other, again) shouldBe "Success"
        ide.awaitQuiet()
      }

      "not verify it when it is closed" in {
        // a verification of this program would not end, so that its verifier would still be there
        val text = slowToParse(9, endless)
        eventually("no verifier is left from the tests before", 10000)(!server.runsSolver)
        val file = project("closed while parsed", text)
        val from = ide.mark
        ide.open(file, text)
        ide.verify(file)
        ide.close(file)
        // no two parses overlap, so another file is parsed only when the parse of the closed one is over
        val other = project("opened after the close", verifying)
        open(ide, other)
        server.runsSolver shouldBe false
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
        withoutRun(ide, file)
      }
    }

    "a verification is running" should {

      // while a verification runs, its progress is sent
      "report its progress before its verdict" in {
        val text = (1 to 5).map(i => s"method m$i(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n").mkString("\n")
        val file = project("progress", text)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        val states = ide.events(from).collect { case s: StateChange => s }
        val beforeVerdict = states.takeWhile(!_.isResult)
        // one report at the start and one for each of the five methods:
        beforeVerdict.filter(_.state == "VerificationRunning").map(_.progress) shouldBe Seq(0.0, 20.0, 40.0, 60.0, 80.0, 100.0)
      }

      // what a verification reports is shown while it runs, as the errors of its run
      "publish its errors while it runs, and leave them when it is stopped" in {
        val file = project("fails while running", failsThenEndless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        diagnosticOf(ide, file, from, "Postcondition of quick might not hold")
        // the run has not ended
        runAnswers(ide, from, ide.mark) shouldBe empty
        ide.stop(file) shouldBe Some(true)
        placeOfStopped(ide, file, from)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        shownDiagnostics(ide, file).exists(_.contains("Postcondition of quick might not hold")) shouldBe true
      }

      // A stop of a running verification is answered at once, and the `Ready` follows when the verifier has ended:
      // nothing of a stopped run may arrive after the next one was asked for.
      "answer a `StopVerification` at once, and send `Ready` not completed when the verifier has ended" in {
        val file = project("stopped", endless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        server.runsSolver shouldBe true
        val stop = ide.stopRequest(file)
        stop.get() shouldBe true
        val ended = placeOfStopped(ide, file, from)
        ide.placeOfAnswer(stop) should be < ended
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
        // nothing of the run follows its `Ready`
        ide.events(ended + 1).collect { case s: StateChange => s } shouldBe empty
      }

      // the extension repeats a stop every 100 ms until it gets a `Ready`; `false` says that nothing new was stopped
      "answer `false` to a `StopVerification` that is repeated while the verifier has not ended" in {
        val file = project("stopped twice", endless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        // the second stop leaves before the first is answered: a verifier takes 25 ms and more to end
        val first = ide.stopRequest(file)
        val second = ide.stopRequest(file)
        first.get() shouldBe true
        second.get() shouldBe false
        ide.placeOfAnswer(second) should be < placeOfStopped(ide, file, from)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        // one `Ready` for the run, and none for the repeated stop
        runAnswers(ide, from, ide.mark).size shouldBe 1
      }

      // a stop ends the run whichever file it names
      "end the run on a `StopVerification` that names another file" in {
        val file = project("stopped by another name", endless)
        val other = project("named in the stop", verifying)
        open(ide, file)
        open(ide, other)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        val stop = ide.stopRequest(other)
        stop.get() shouldBe true
        // the `Ready` of a run names the file of its `Verify`
        ide.placeOfAnswer(stop) should be < placeOfStopped(ide, file, from)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        runAnswers(ide, from, ide.mark).size shouldBe 1
      }

      // one run at a time: a `Verify` that arrives while a run is outstanding is refused, and it is answered
      "refuse a `Verify` of the same file and of another one, and go on verifying" in {
        // today the second `Verify` replaces the run
        val file = project("goes on verifying", endless)
        val other = project("refused", verifying)
        open(ide2, file)
        open(ide2, other)
        val from = ide2.mark
        ide2.verify(file)
        backendRuns(ide2, from)
        Seq(file, other).foreach { refused =>
          val sent = ide2.mark
          ide2.verify(refused)
          ide2.await(s"the refusal of ${refused.getFileName}", sent) { case n: NotStarted if n.uri == uriOf(refused) => n }
        }
        ide2.awaitQuiet(quietMs = 1500)
        // the run has not been answered, and its verifier is still there
        runAnswers(ide2, from, ide2.mark).collect { case s: StateChange => s } shouldBe empty
        server2.runsSolver shouldBe true

        ide2.stop(file) shouldBe Some(true)
        placeOfStopped(ide2, file, from)
        eventually("the verifier has gone", 10000)(!server2.runsSolver)
        // the refusals have left nothing behind
        val again = ide2.mark
        ide2.verify(other)
        verdictOf(ide2, other, again) shouldBe "Success"
        ide2.awaitQuiet()
        answersOf(ide2, file, from) shouldBe empty
      }

      // a run that is being stopped is outstanding until its `Ready` is sent, so two verifications never overlap
      "refuse a `Verify` that arrives while the stopped verifier has not ended" in {
        val file = project("still being stopped", endless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        // the `Verify` leaves right behind the stop: a verifier takes 25 ms and more to end
        val sent = ide.mark
        val stop = ide.stopRequest(file)
        ide.verify(file)
        stop.get() shouldBe true
        val refused = ide.placeOf("the refusal", sent) { case n: NotStarted if n.uri == uriOf(file) => n }
        refused should be < placeOfStopped(ide, file, sent)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        // the refusal and the `Ready` of the stopped run
        runAnswers(ide, sent, ide.mark).size shouldBe 2
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
      }

      // a run is of the texts as they were when its `Verify` arrived
      "verify the text as it was when the `Verify` arrived, when an edit follows at once" in {
        val file = project("edited behind", failing)
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        ide.edit(file, verifying)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        parsed(ide, file)
        ide.awaitQuiet()
        answersOf(ide, file, from) shouldBe Seq("VerificationFailed")

        // the next run is of the text of the edit
        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      "stop it when its file is closed" in {
        val file = project("closed", endless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        server.runsSolver shouldBe true
        ide.close(file)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
        withoutRun(ide, file)
      }
    }

    "a file is verified again" should {

      // the errors of a verification are cleared when the next run begins, and then those of that run are shown
      "take the errors of the last verification back when the next run begins, and show what that run reports" in {
        val file = project("verified twice", failing)
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        ide.awaitQuiet()

        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        ide.awaitQuiet()
        publishedFor(ide, file, from).headOption.map(_.items.size) shouldBe Some(0)
        shownDiagnostics(ide, file).size shouldBe 1
      }

      // a `Verify` that is refused begins no run, so it clears nothing
      "leave the errors of the last verification when a `Verify` is refused" in {
        val file = project("refused and kept", failsThenEndless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        diagnosticOf(ide, file, from, "Postcondition of quick might not hold")
        val sent = ide.mark
        ide.verify(file)
        ide.await("the refusal", sent) { case n: NotStarted if n.uri == uriOf(file) => n }
        ide.awaitQuiet(quietMs = 1500)
        shownDiagnostics(ide, file).exists(_.contains("Postcondition of quick might not hold")) shouldBe true
        ide.stop(file) shouldBe Some(true)
        placeOfStopped(ide, file, from)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet()
      }

      // the extension counts the diagnostics that are there when `Ready` arrives, so the old errors go before it
      "take the errors of the last verification back before the `Ready` of a run that reports none" in {
        val file = project("corrected and verified", failing)
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        ide.awaitQuiet()

        // the body gets what the postcondition asks for; the edit does not touch the place of the error
        ide.insert(file, 3, 8, " + 1")
        parsed(ide, file)
        ide.awaitQuiet()
        // a parse does not take the errors of a verification back
        shownDiagnostics(ide, file).exists(_.contains("Postcondition of m might not hold")) shouldBe true

        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        val beforeAnswer = ide.events(from).takeWhile { case s: StateChange => !s.isResult; case _ => true }
        beforeAnswer.exists { case d: Diagnostics => d.uri == uriOf(file) && d.items.isEmpty; case _ => false } shouldBe true
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      // nothing of a run follows its `Ready`: the extension matches answers by their order, and would take it for
      // the answer to its next `Verify`
      "answer a `Verify` that follows the `Ready` of a stopped run with its own verdict only" in {
        // what the stopped verification still sends must not be taken for the new one's
        val file = project("verified again", endless)
        open(ide2, file)
        val before = ide2.mark
        ide2.verify(file)
        backendRuns(ide2, before)
        ide2.stop(file) shouldBe Some(true)
        placeOfStopped(ide2, file, before)
        // the extension sends the next `Verify` when it has the `Ready`
        ide2.edit(file, verifying)
        val from = ide2.mark
        ide2.verify(file)
        verdictOf(ide2, file, from) shouldBe "Success"
        parsed(ide2, file)
        ide2.awaitQuiet(quietMs = 1500)
        runAnswers(ide2, from, ide2.mark).size shouldBe 1
        shownDiagnostics(ide2, file) shouldBe empty
      }
    }

    "no `Verify` is outstanding" should {

      // The extension sends a stop only while it takes a run as outstanding, and only a `Ready` or a
      // `VerificationNotStarted` changes that. So a stop without a run is answered with a `Ready` too.
      "send `Ready` not completed for the file that a `StopVerification` names, and then the answer" in {
        val file = project("nothing to stop", verifying)
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()

        from = ide.mark
        val stop = ide.stopRequest(file)
        stop.get() shouldBe true
        placeOfStopped(ide, file, from) should be < ide.placeOfAnswer(stop)
        ide.awaitQuiet()
        runAnswers(ide, from, ide.mark).size shouldBe 1
      }
    }

    "a file imports another" should {

      // a change concerns every open root that reads the changed file, and an error is shown in the file it is in
      "verify a file with an import, report an error typed into the imported file for that file, and verify again once it is taken out" in {
        val lib = write("import/lib.vpr", library)
        val root = write("import/root.vpr", importing)
        open(ide, root)
        var from = ide.mark
        ide.verify(root)
        verdictOf(ide, root, from) shouldBe "Success"
        ide.awaitQuiet()

        // a change concerns every open root that reads the changed file
        open(ide, lib)
        from = ide.mark
        edit(ide, lib, "function f(): Int { true }\n")
        diagnosticOf(ide, lib, from, "incompatible type")
        shownDiagnostics(ide, root) shouldBe empty

        edit(ide, lib, library)
        shownDiagnostics(ide, lib) shouldBe empty
        from = ide.mark
        ide.verify(root)
        verdictOf(ide, root, from) shouldBe "Success"
      }

      // the extension learns from `SetupProject` which files belong to a root, and names the root in the `Verify`
      // for any of them
      "tell the IDE the project of a root when a parse of it has returned: the files it imports" in {
        val lib = write("project/lib.vpr", library)
        val root = write("project/root.vpr", importing)
        val alone = write("project/alone.vpr", verifying)
        val from = ide.mark
        open(ide, root) // the file it imports is not open
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq(uriOf(lib)))
        open(ide, alone)
        setupsOf(ide, alone, from).lastOption shouldBe Some(Seq.empty)
      }

      // a parse reads every open file as the editor has it, not from disk
      "parse a root with the texts that the editor has of it and of the files it imports" in {
        val lib = write("unsaved/lib.vpr", library)
        val root = write("unsaved/root.vpr", importing)
        open(ide, root)
        open(ide, lib)
        // neither change is saved: on disk no file has a function `h`
        edit(ide, root, importing.replace("f() == 1", "h() == 2"))
        shownDiagnostics(ide, root) should not be empty
        ide.append(lib, "function h(): Int { 2 }\n")
        parsed(ide, root)
        ide.awaitQuiet()
        shownDiagnostics(ide, root) shouldBe empty
        shownDiagnostics(ide, lib) shouldBe empty
        val from = ide.mark
        ide.verify(root)
        verdictOf(ide, root, from) shouldBe "Success"
      }

      // an imported file is not parsed by itself: a request for it is answered from the record of its root
      "answer a request for an imported file from the parse of the file that imports it" in {
        val lib = write("leaf/lib.vpr", library)
        val root = write("leaf/root.vpr", importing)
        open(ide, root)
        open(ide, lib)
        ide.symbolNames(lib) shouldBe Seq("f")
        // the use of `f` in the root:
        ide.definitionsAt(root, line = 2, character = 9) shouldBe Seq((uriOf(lib), 0))
        // a request that follows an edit of the imported file waits for the parse of the root
        ide.append(lib, "function h(): Int { 2 }\n")
        ide.symbolNames(lib) shouldBe Seq("f", "h")
        ide.awaitQuiet()
      }

      // with several roots, from the record that was replaced last
      "answer a request for a file that two roots import from the root that was parsed last" in {
        // the imported file uses `g` at 0:20, and each root declares a `g` of its own, on another line
        val lib = write("two-roots/lib.vpr", "function f(): Int { g() }\n")
        val one = write("two-roots/one.vpr", "import \"lib.vpr\"\nfunction g(): Int { 1 }\n")
        val two = write("two-roots/two.vpr", "import \"lib.vpr\"\n\n\nfunction g(): Int { 2 }\n")
        open(ide, one)
        open(ide, two)
        ide.open(lib, Files.readString(lib))
        Seq(one, two).foreach(parsed(ide, _))

        ide.append(two, "// more\n")
        parsed(ide, two)
        ide.definitionsAt(lib, line = 0, character = 20).distinct shouldBe Seq((uriOf(two), 3))
        ide.append(one, "// more\n")
        parsed(ide, one)
        ide.definitionsAt(lib, line = 0, character = 20).distinct shouldBe Seq((uriOf(one), 1))
        ide.awaitQuiet()
      }

      // The extension sends this on "unpin project". The file becomes a root, and the IDE is told that it has left
      // the project of its old root.
      "make an imported file a root when a `Verify` names it, and a leaf again when its old root is parsed after the run" in {
        val lib = write("unpin/lib.vpr", library)
        val root = write("unpin/root.vpr", importing)
        var from = ide.mark
        open(ide, root)
        open(ide, lib)
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq(uriOf(lib)))

        from = ide.mark
        ide.verify(lib)
        verdictOf(ide, lib, from) shouldBe "Success"
        val unpinned = ide.placeOf("the project of the old root without the file", from) {
          case p: SetupProject if p.root == uriOf(root) && p.others.isEmpty => p
        }
        val answered = ide.placeOf("the answer", from) { case s: StateChange if s.isResult && s.uri.contains(uriOf(lib)) => s }
        unpinned should be < answered
        ide.awaitQuiet()

        // the run is over: the next parse of the old root makes the file its leaf again
        from = ide.mark
        ide.append(root, "// more\n")
        parsed(ide, root)
        ide.awaitQuiet()
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq(uriOf(lib)))
      }

      // a file that a `Verify` made a root is a leaf again when a parse of a root that imports it returns and its
      // run is over, not before
      "leave a file that a `Verify` has named a root while its run is outstanding, also when its old root is parsed" in {
        val lib = write("unpin-run/lib.vpr", failsThenEndless)
        val root = write("unpin-run/root.vpr", "import \"lib.vpr\"\n")
        open(ide2, root)
        open(ide2, lib)
        var from = ide2.mark
        ide2.verify(lib)
        // the verification runs, and has reported the error of its first method
        diagnosticOf(ide2, lib, from, "Postcondition of quick might not hold")
        ide2.append(root, "// more\n")
        parsed(ide2, root)
        ide2.awaitQuiet()
        // the old root was parsed, and its project is without the file
        setupsOf(ide2, root, from).filter(_.nonEmpty) shouldBe empty
        setupsOf(ide2, root, from) should not be empty
        // what the run has reported for the file is still shown
        shownDiagnostics(ide2, lib).exists(_.contains("Postcondition of quick might not hold")) shouldBe true
        ide2.stop(lib) shouldBe Some(true)
        placeOfStopped(ide2, lib, from)
        eventually("the verifier has gone", 10000)(!server2.runsSolver)

        from = ide2.mark
        ide2.append(root, "// more\n")
        parsed(ide2, root)
        ide2.awaitQuiet()
        setupsOf(ide2, root, from).lastOption shouldBe Some(Seq(uriOf(lib)))
      }

      // a record is of the current text while every file that its parse read still has the version that was read
      "parse a root again when a file that it imports is edited while the root is parsed for the first time" in {
        val lib = write("first-parse/lib.vpr", library)
        val text = slowToParse(9, "import \"lib.vpr\"\nmethod m() {\n  var x: Int := f()\n}\n")
        val root = write("first-parse/root.vpr", text)
        open(ide, lib)
        val from = ide.mark
        ide.open(root, text) // parsed for seconds; this parse is the first to find that the root imports the file
        ide.edit(lib, "function f(): Bool { true }\n")
        diagnosticOf(ide, root, from, "incompatible type")
        parsed(ide, root)
        ide.awaitQuiet()
      }

      // a run parses the texts as they are when its `Verify` arrives, also those of the imported files
      "verify a root with the text of an imported file that was edited while the root was parsed for the first time" in {
        val lib = write("first-parse-verify/lib.vpr", library)
        val text = slowToParse(9, importing)
        val root = write("first-parse-verify/root.vpr", text)
        open(ide, lib)
        val from = ide.mark
        ide.open(root, text) // parsed for seconds
        ide.edit(lib, "function f(): Int { 2 }\n")
        ide.verify(root)
        verdictOf(ide, root, from, timeoutMs = 120000) shouldBe "VerificationFailed"
        parsed(ide, root)
        ide.awaitQuiet()
      }

      // with a type error the feature data of the last parse is kept, but the project and the versions are those
      // of this parse
      "parse a root again when an imported file is edited whose import was typed together with an error" in {
        val lib = write("import-with-error/lib.vpr", library)
        val root = write("import-with-error/root.vpr", verifying)
        open(ide, lib)
        open(ide, root)
        // this parse stops at an earlier phase than the one before it: what the features need is kept
        edit(ide, root, "import \"lib.vpr\"\nmethod m() {\n  var x: Int := f()\n  var y: Int := true\n}\n")
        shownDiagnostics(ide, root).size shouldBe 1
        edit(ide, lib, "function f(): Bool { true }\n")
        parsed(ide, root)
        ide.awaitQuiet()
        shownDiagnostics(ide, root).size shouldBe 2
      }

      // a root's project is the files that its last parse with a tree imported, also when that parse found a type error
      "make an imported file a root of its own when its import is deleted, also when the root then has a type error" in {
        val lib = write("import-deleted/lib.vpr", library)
        val root = write("import-deleted/root.vpr", importing)
        var from = ide.mark
        open(ide, root)
        open(ide, lib)
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq(uriOf(lib)))

        // without the import, `f` is not declared
        from = ide.mark
        edit(ide, root, importing.replace("import \"lib.vpr\"\n", ""))
        shownDiagnostics(ide, root) should not be empty
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq.empty)
        // the file is parsed as a root now: an error typed into its body is published
        from = ide.mark
        ide.change(lib, (0, 20), (0, 21), "true")
        diagnosticOf(ide, lib, from, "incompatible type")
        ide.symbolNames(lib) shouldBe Seq("f")
        ide.awaitQuiet()
      }

      // answering a request changes no project: only a parse does
      "not make a file a leaf again by answering a request that waited for the parse that dropped its import" in {
        val lib = write("import-dropped/lib.vpr", library)
        val text = slowToParse(9, "import \"lib.vpr\"\nmethod m() {\n}\n")
        val root = write("import-dropped/root.vpr", text)
        open(ide, root)
        open(ide, lib)
        val from = ide.mark
        ide.edit(root, text.replace("import \"lib.vpr\"\n", "")) // parsed for seconds
        val waiting = ide.symbolsRequest(lib) // the file is still a leaf: the request waits for the parse of the root
        parsed(ide, root)
        waiting.get()
        ide.awaitQuiet()
        setupsOf(ide, root, from).lastOption shouldBe Some(Seq.empty)
        // the file is a root of its own, and what is asked about it now is answered from its own parse
        ide.symbolNames(lib) shouldBe Seq("f")
        val edited = ide.mark
        edit(ide, lib, "function f(): Int { true }\n")
        diagnosticOf(ide, lib, edited, "incompatible type")
      }

      // a close and an open give a file a new text, whatever its version
      "parse a root again when a file that it imports is closed and opened with another text at the same version" in {
        val lib = write("reopened/lib.vpr", library)
        val root = write("reopened/root.vpr", "import \"lib.vpr\"\nmethod m() {\n  var x: Int := f()\n}\n")
        open(ide, root)
        open(ide, lib)
        shownDiagnostics(ide, root) shouldBe empty
        val slow = slowToParse(9, verifying)
        val busy = project("reopened busy", slow)
        ide.open(busy, slow) // parsed for seconds: the close and the open arrive while no other parse can start
        ide.close(lib)
        ide.open(lib, "function f(): Bool { true }\n") // the editor counts from 1 again
        parsed(ide, root)
        ide.awaitQuiet()
        shownDiagnostics(ide, root).exists(_.contains("incompatible type")) shouldBe true
        parsed(ide, busy)
        ide.awaitQuiet()
      }

      // VS Code does not ask again by itself for a file that was not edited
      "ask the IDE to fetch the inlay hints of a root again when an edit of an imported file has changed them" in {
        val lib = write("refresh/lib.vpr", "function f(x: Int): Int { 1 }\n")
        val root = write("refresh/root.vpr", "import \"lib.vpr\"\nmethod m() {\n  assert f(1) == 1\n}\n")
        open(ide, root)
        open(ide, lib)
        // the argument of the call in the root is shown with the name of the parameter
        ide.inlayHintsRequest(root).get() should contain ("x:")
        val from = ide.mark
        ide.change(lib, (0, 11), (0, 12), "y") // the parameter gets another name
        ide.await("the request to fetch the inlay hints again", from) {
          case r: ServerRequest if r.method == "workspace/inlayHint/refresh" => r
        }
        ide.inlayHintsRequest(root).get() should contain ("y:")
        ide.awaitQuiet()
      }
    }

    "a `Verify` has parser options" should {

      // a run is parsed with the parser options of its `Verify`, and every later parse with those of the last `Verify`
      "parse its text with these options, and so the texts of the edits that follow" in {
        // the parses of this server get other options, so it is a server of its own
        val server = startServer("parser-options", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        try {
          // a declaration of the ADT plugin: without the plugin it is a syntax error
          val text = "adt Flag {\n  On()\n  Off()\n}\n"
          val file = project("parser options", text)
          client.open(file, text)
          parsed(client, file, timeoutMs = 180000)
          client.awaitQuiet()
          shownDiagnostics(client, file) shouldBe empty

          var from = client.mark
          client.verify(file, customArgs = "--disableCaching --disableAdtPlugin")
          verdictOf(client, file, from, timeoutMs = 180000) shouldBe "ParsingFailed"
          client.awaitQuiet()

          // an edit is parsed with the options of the last `Verify`
          client.append(file, "// more\n")
          parsed(client, file)
          client.awaitQuiet()
          shownDiagnostics(client, file) should not be empty

          from = client.mark
          client.verify(file)
          verdictOf(client, file, from, timeoutMs = 180000) shouldBe "Success"
          client.awaitQuiet()
          shownDiagnostics(client, file) shouldBe empty
        } finally {
          client.close()
        }
      }

      // every `Verify` is answered: with `Ready` and `Error` when the parser throws
      "answer it when the parser throws" in {
        // without an answer the IDE would wait for its timeout
        // the parses of this server get other options, so it is a server of its own
        val server = startServer("parser-throws", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        try {
          val file = project("parser throws", verifying)
          open(client, file)
          val from = client.mark
          client.verify(file, customArgs = "--disableCaching --plugin no.such.Plugin")
          val answer = client.await("the answer", from) {
            case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s
          }
          answer.success shouldBe "Error"
          answer.error should not be empty // the reason, which the IDE shows
          // the error itself has been published by then
          client.events(from).takeWhile(_ != answer).collect { case d: Diagnostics if d.uri == uriOf(file) && d.items.nonEmpty => d } should not be empty
          client.awaitQuiet()
          runAnswers(client, from, client.mark).size shouldBe 1
        } finally {
          client.close()
        }
      }
    }

    "files are opened and closed" should {

      "not keep threads for the files that were closed" in {
        /** opens a file of a project of its own, as an IDE does, and closes it again */
        def openAndClose(name: String): Unit = {
          val file = project(name, verifying)
          open(ide, file)
          ide.close(file)
          ide.awaitQuiet(quietMs = 100)
        }
        val files = 20
        // the server's own pools have their threads after these
        (1 to 5).foreach(i => openAndClose(s"opened before $i"))
        val before = server.threadNames
        (1 to files).foreach(i => openAndClose(s"opened and closed $i"))
        val left = server.threadNames.diff(before)
        // threads that a pool starts late are allowed; a thread per file is not
        val byName = left.groupBy(_.replaceAll("\\d+", "#")).toSeq.map { case (name, group) => s"${group.size} x $name" }.sorted
        withClue(s"threads that were started for $files files and are still there: ${byName.mkString(", ")}. ") {
          left.size should be < files
        }
      }
    }

    "it has default options" should {

      "parse a fourth file after three others were opened, edited and closed" in {
        // a file that was parsed and never verified must not keep one of the three places
        val server = startServer("default", "--serverMode", "LSP", "--singleClient")
        val client = connect(server)
        try {
          for (i <- 1 to 4) {
            val file = project(s"file $i", verifying)
            client.open(file, verifying)
            // the first edit follows the first open of the connection at once, and is not lost
            client.edit(file, verifying.replace("method m(", "method edited("))
            // answered when the text of the edit is parsed
            client.symbolNames(file, timeoutMs = if (i == 1) 120000 else 30000) should contain ("edited")
            client.awaitQuiet()
            client.close(file)
            client.awaitQuiet()
          }
        } finally {
          client.close()
        }
      }
    }

    "it has four threads, so that one is free beside those of the connection and of a job" should {

      // a stop ends a run that waits for its parse at once: the `Ready` and the answer do not wait for the parser
      "answer a `StopVerification` during a parse before the parser has returned" in {
        val server = startServer("four-threads", "--serverMode", "LSP", "--singleClient", "--nThreads", "4")
        val client = connect(server)
        try {
          val text = slowToParse(10, mistyped)
          val file = project("stopped at once", text)
          val from = client.mark
          client.open(file, text)
          client.verify(file)
          val stop = client.stopRequest(file)
          stop.get(120000) shouldBe true
          placeOfStopped(client, file, from) should be < client.placeOfAnswer(stop)
          // the error of the text tells when its parse has returned
          client.placeOfAnswer(stop) should be < publication(client, file, from, "incompatible type", timeoutMs = 180000)._1
        } finally {
          client.close()
        }
      }
    }

    "it has three threads" should {

      // with three pool threads a running job takes the last one; its reports and a stop still get through
      "report that a verification runs, and answer a stop, while it runs" in {
        // three threads are the default on a machine with up to three cores
        val server = startServer("three-threads", "--serverMode", "LSP", "--singleClient", "--nThreads", "3")
        val client = connect(server)
        try {
          val file = project("three threads", endless)
          open(client, file)
          val from = client.mark
          client.verify(file)
          backendRuns(client, from, timeoutMs = 120000)
          client.stop(file, timeoutMs = 5000) shouldBe Some(true)
          placeOfStopped(client, file, from)
        } finally {
          client.close()
        }
      }
    }

    "the IDE sends `shutdown` while a file is being parsed for its verification" should {

      "answer within three seconds, although the parser takes longer" in {
        // the IDE waits three seconds for this answer
        val server = startServer("shutdown", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        try {
          val text = slowToParse(10, verifying)
          val file = project("shut down", text)
          client.open(file, text)
          client.verify(file)
          // the server has read both, which a server that has just started takes its time for
          client.sync(timeoutMs = 120000)
          val start = System.nanoTime()
          client.server.shutdown().get(20, java.util.concurrent.TimeUnit.SECONDS)
          val took = (System.nanoTime() - start) / 1000000
          withClue(s"the answer took $took ms. ") { took should be < 3000L }
        } finally {
          client.close()
        }
      }
    }

    "the IDE goes away" should {

      "end with exit code 0, also while it verifies" in {
        val server = startServer("left-alone", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        val file = project("left alone", endless)
        open(client, file)
        val from = client.mark
        client.verify(file)
        backendRuns(client, from, timeoutMs = 120000)
        client.close()
        server.awaitExit(20000) shouldBe Some(0)
      }
    }

    "the IDE goes away while what the features need is worked out for a large file" should {

      "end with exit code 0" in {
        // working that out takes longer than the second that the server's shutdown waits
        val server = startServer("left-while-storing", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        val text = (1 to 6000).map(i => s"method m$i(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n").mkString + mistyped
        val file = project("large", text)
        val from = client.mark
        client.open(file, text)
        // a parse that has returned sends its errors, and then works out what the features need
        publication(client, file, from, "incompatible type", timeoutMs = 180000)
        client.close()
        try server.awaitExit(20000) shouldBe Some(0) finally server.destroy()
      }
    }

    "edits, requests, `Verify` and stops for two files and a file that they import come in a random mix for some seconds" should {

      // What has to hold under any order of events: every `Verify` is answered once, nothing of a run follows its
      // answer, a run is of the texts of its `Verify`, and two runs never overlap.
      "answer every `Verify` once and every request, and show the diagnostics of the final texts" in {
        val server = startServer("stress", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        try {
          // a run that failed can be tried again with its seed; the timing still differs
          val seed = sys.env.get("STRESS_SEED").map(_.toLong).getOrElse(System.currentTimeMillis())
          val random = new scala.util.Random(seed)
          val files = Seq("first", "second").map(name => write(s"stress/$name.vpr", verifying))
          files.foreach(open(client, _))
          // a file that the two import in some of their texts; it is opened, edited and closed
          val lib = write("stress/lib.vpr", library)
          var libOpen = false
          def libText(): String = random.nextInt(3) match {
            case 0 => library
            case 1 => "function f(): Int { 2 }\n"
            case _ => "function f(): Bool { true }\n"
          }
          val warmUp = client.mark
          client.verify(files.head)
          verdictOf(client, files.head, warmUp, timeoutMs = 180000) shouldBe "Success"
          client.awaitQuiet()

          def someText(): String = random.nextInt(10) match {
            case 0 => failing
            case 8 => importing
            case 9 => slowToParse(7, importing)
            case 1 => mistyped
            case 2 => misspelt
            case 3 => inconsistent
            case 4 => slowToParse(7, verifying)
            case 5 => endless
            case _ => (1 to 1 + random.nextInt(4)).map(i => verifying.replace("method m(", s"method m$i(")).mkString("\n")
          }
          /** a line of the text that the editor has of `file`, and a character in it */
          def somewhere(file: Path): (Int, Int) = {
            val lines = client.text(file).split("\n", -1)
            val line = random.nextInt(lines.length)
            (line, random.nextInt(lines(line).length + 1))
          }

          val asked = ArrayBuffer[Asked]()
          val requests = ArrayBuffer[Pending[_]]()
          var stopping: Option[Pending[Boolean]] = None
          /** as the extension sees it: any `Ready` and any `VerificationNotStarted` answers the last `Verify` */
          def outstanding: Boolean = asked.lastOption.exists(verify => runAnswers(client, verify.at, client.mark).isEmpty)
          def stop(): Unit = {
            asked.last.stops += 1
            val request = client.stopRequest(asked.last.file)
            requests += request
            stopping = Some(request)
          }

          val start = client.mark
          val end = System.currentTimeMillis() + 8000
          while (System.currentTimeMillis() < end) {
            val file = files(random.nextInt(files.size))
            random.nextInt(13) match {
              case 12 =>
                // The tab of a file is closed and opened again. The extension stops the run of a file that is closed.
                client.close(file)
                if (outstanding && asked.last.file == file && stopping.forall(_.isAnswered)) stop()
                Thread.sleep(random.nextInt(50))
                client.open(file, someText())
              case 0 | 1 | 2 => client.edit(file, someText())
              case 10 =>
                if (!libOpen) {
                  client.open(lib, libText())
                  libOpen = true
                } else if (random.nextInt(4) == 0) {
                  client.close(lib)
                  libOpen = false
                } else client.edit(lib, libText())
              case 11 => if (libOpen) requests += client.symbolsRequest(lib) else client.edit(file, importing)
              case 3 => client.insert(file, 0, 0, s"// ${random.nextInt(1000)}\n")
              case 4 =>
                val (line, character) = somewhere(file)
                requests += client.hoverRequest(file, line, character)
              case 5 => requests += client.symbolsRequest(file)
              case 6 =>
                val (line, character) = somewhere(file)
                requests += client.definitionRequest(file, line, character)
              case 7 => requests += client.formatRequest(file)
              case _ =>
                // What the extension does: one `Verify` at a time; a stop only while one is
                // outstanding, naming its file; the next `Verify` only after a `Ready` or a
                // `VerificationNotStarted`; and nothing of these while a stop is unanswered.
                if (stopping.forall(_.isAnswered)) {
                  if (!outstanding) {
                    asked += new Asked(file, client.mark)
                    client.verify(file)
                  } else if (random.nextInt(4) == 0) stop()
                }
            }
            Thread.sleep(random.nextInt(30))
          }

          withClue(s"with the seed $seed: ") {
            // to rest: the last run ends or is stopped, as the extension stops it
            stopping.foreach(_.get())
            if (outstanding) {
              stop()
              stopping.foreach(_.get())
              eventually("an answer to the last `Verify`", 60000)(!outstanding)
            }
            // the final texts, each with a `Verify`, so that what is shown is of them alone:
            // the errors of a verification stay until the next run of the file
            if (libOpen) client.edit(lib, library) else client.open(lib, library)
            client.edit(files(0), misspelt)
            client.edit(files(1), verifying)
            Seq(files(0) -> "ParsingFailed", files(1) -> "Success").foreach { case (file, verdict) =>
              val from = client.mark
              asked += new Asked(file, from)
              client.verify(file)
              verdictOf(client, file, from, timeoutMs = 120000) shouldBe verdict
            }
            (files :+ lib).foreach(parsed(client, _))
            client.awaitQuiet(quietMs = 1500)

            // every request was answered
            val deadline = System.currentTimeMillis() + 30000
            requests.filterNot(request => request.awaitAnswer(math.max(0L, deadline - System.currentTimeMillis()))).map(_.what) shouldBe empty

            // every `Verify` got exactly one answer of its own, and nothing else was sent that the
            // extension takes for an answer, but one `Ready` for each stop that came too late: a stop
            // without a run is answered with a `Ready`
            runAnswers(client, start, asked.head.at) shouldBe empty
            val ends = asked.map(_.at).drop(1) :+ client.mark
            asked.zip(ends).foreach { case (verify, until) =>
              val answers = runAnswers(client, verify.at, until)
              withClue(s"the `Verify` of ${verify.file.getFileName}, with ${verify.stops} stops, got ${answers.mkString(", ")}: ") {
                answers should not be empty
                answers.size should be <= 1 + verify.stops
                answers.count { case s: StateChange => s.isResult; case _ => true } should be <= 1
                answers.forall {
                  case s: StateChange => s.uri.contains(uriOf(verify.file))
                  case n: NotStarted => n.uri == uriOf(verify.file)
                  case _ => false
                } shouldBe true
              }
            }

            // the diagnostics shown are those of the final texts
            shownDiagnostics(client, files(0)).size shouldBe 1
            shownDiagnostics(client, files(0)).head should include ("Parse error")
            shownDiagnostics(client, files(1)) shouldBe empty
            shownDiagnostics(client, lib) shouldBe empty
            // and so is the answer for the root that type checks; the imported file can be a leaf of the
            // root with the syntax error, which has no tree to take its symbols from
            client.symbolNames(files(1)) shouldBe Seq("m", "x", "y")

            // the server is alive and has reported no exception
            server.isAlive shouldBe true
            // a verifier that is stopped prints the stack trace of the interrupt that stopped it
            val traces = server.output.foldLeft(Vector.empty[Vector[String]])((blocks, line) =>
              if (line.startsWith("\tat ") && blocks.nonEmpty) blocks.init :+ (blocks.last :+ line)
              else if (line.contains("Exception")) blocks :+ Vector(line)
              else blocks)
            traces.filterNot(_.head.contains("InterruptedException")).flatten shouldBe empty
          }
        } finally {
          client.close()
        }
      }
    }
  }
}

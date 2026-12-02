// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.nio.file.{Files, Path}

/** Tests of the LSP mode that know nothing about the server's code. Each server under test is a
  * process of its own, started the way the Viper IDE starts it, and [[LspClient]] plays the IDE:
  * it opens, edits and closes files, asks for verifications, and keeps what the server sends.
  *
  * The tests of today's behaviour do what an IDE does, and they keep away from a few sequences
  * whose outcome today depends on timing: they let a parse end before they edit the file again
  * or ask for its verification, they stop or close a verification only once the backend runs,
  * and they leave a moment between a stop and the next `Verify` of the same file. What is wanted
  * for a `Verify` that follows a stop or another `Verify` at once has tests of its own.
  */
class LspBlackBoxTests extends BlackBoxSuite {

  import LspClient._

  /** The options of the servers here: as the IDE starts a server, plus room. A server with
    * default options has a test of its own below.
    *
    * The pool of these servers is the default one: as many threads as the machine has cores, and
    * at least three. A connection holds two of them, so with three a verification or a parse takes
    * the last one, and what else needs a pool thread waits until that job has ended. The tests on
    * these servers hold either way. What is true only with a certain number of threads is tested
    * on a server that is started with that number, and the test says so. */
  private val roomy = Seq("--maximumActiveJobs", "1000")

  private var server: ServerProcess = _
  private var ide: LspClient = _
  /** a second server and its IDE */
  private var server2: ServerProcess = _
  private var ide2: LspClient = _

  private val verifying = "method m(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n"
  private val failing = verifying.replace("y == x", "y == x + 1")
  /** a consistency error: it is neither a syntax error nor a type error, and the file has no program */
  private val inconsistent = "method two() returns (a: Int, b: Int)\nmethod m() {\n  var x: Int\n  x, x := two()\n}\n"

  override def beforeAll(): Unit = {
    super.beforeAll()
    server = startServer("main", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
    server2 = startServer("second", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
    ide = connect(server)
    ide2 = connect(server2)
    // the first verification of a JVM takes seconds; no test should wait for it
    Seq(ide, ide2).foreach { client =>
      val file = write(s"warm-up-${client.hashCode}/warm_up.vpr", verifying)
      client.open(file, verifying)
      client.awaitQuiet()
      val from = client.mark
      client.verify(file)
      verdictOf(client, file, from, timeoutMs = 180000) shouldBe "Success"
      client.awaitQuiet()
    }
  }

  override def afterAll(): Unit = {
    Seq(ide, ide2).foreach(client => Option(client).foreach(_.close()))
    super.afterAll()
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

  /** opens a file and waits until the server has nothing more to say about that */
  private def open(client: LspClient, file: Path): Unit = {
    client.open(file, Files.readString(file))
    client.awaitQuiet()
  }

  /** edits a file and waits for the end of the parse that the edit starts */
  private def edit(client: LspClient, file: Path, text: String): Unit = {
    val from = client.mark
    client.edit(file, text)
    client.await("the start of the edit's parse", from) { case s: StateChange if s.state == "ConstructingAst" => s }
    client.awaitQuiet()
  }

  /** the verdict that answers the `Verify` of `file`; fails if the server says instead that the
    * verification was not started */
  private def verdictOf(client: LspClient, file: Path, from: Int, timeoutMs: Long = 60000): String =
    client.await(s"the answer to the Verify of ${file.getFileName}", from, timeoutMs) {
      case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s.success
      case NotStarted(_, uri) if uri == uriOf(file) => fail(s"the verification of ${file.getFileName} was not started")
    }

  /** a diagnostic of `file` that contains `text`; waits for it */
  private def diagnosticOf(client: LspClient, file: Path, from: Int, text: String): String =
    client.await(s"a diagnostic for ${file.getFileName} with `$text`", from) {
      case d: Diagnostics if d.uri == uriOf(file) && d.messages.exists(_.contains(text)) => d.messages.find(_.contains(text)).get
    }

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

  /** the diagnostics the IDE shows for `file`: the last ones the server has published */
  private def shownDiagnostics(client: LspClient, file: Path): Seq[String] =
    client.events().collect { case d: Diagnostics if d.uri == uriOf(file) => d.messages }.lastOption.getOrElse(Seq.empty)

  private def parseStarted(client: LspClient, from: Int, timeoutMs: Long = 60000): Unit =
    client.await("the start of the parse", from, timeoutMs) { case s: StateChange if s.state == "ConstructingAst" => s }

  /** waits until the backend runs for a `Verify` of [[endless]]: its first method is verified */
  private def backendRuns(client: LspClient, from: Int, timeoutMs: Long = 60000): Unit =
    client.await("the progress of the verification", from, timeoutMs) {
      case s: StateChange if s.state == "VerificationRunning" && s.progress > 0 => s
    }

  /** How many ms the server of `client` takes now to parse `text`, measured on a file of its own.
    * Nothing tells a client when a parse has ended that was given up; a test waits this long.
    */
  private def parseTimeOf(client: LspClient, name: String, text: String): Long = {
    val file = project(s"$name timed", "\n")
    open(client, file)
    val from = client.mark
    val start = System.currentTimeMillis()
    client.edit(file, text)
    client.await("the result of the parse", from, timeoutMs = 300000) { case u: Unhandled if u.msgType == "ast_construction_result" => u }
    val took = System.currentTimeMillis() - start
    client.awaitQuiet()
    client.close(file)
    client.awaitQuiet()
    took
  }

  /** the `Ready` that the server sends for a file whose verification was stopped or closed */
  private def stoppedNotice(client: LspClient, file: Path, from: Int): StateChange =
    client.await(s"the notice that ${file.getFileName} is no longer verified", from) {
      case s: StateChange if s.state == "Ready" && s.verificationCompleted == 0.0 && s.uri.contains(uriOf(file)) => s
    }

  // ---------------------------------------------------------------------------------------------

  "A ViperServer in LSP mode" when {

    "the IDE sends `Verify`" should {

      "answer `Success` for a file that verifies, and leave it without diagnostics" in {
        val file = project("verifies", verifying)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      "answer `VerificationFailed` for a file that does not verify, and publish the error" in {
        val file = project("fails", failing)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "VerificationFailed"
        diagnosticOf(ide, file, from, "Postcondition of m might not hold")
        ide.awaitQuiet()
        shownDiagnostics(ide, file).size shouldBe 1
      }

      "answer `ParsingFailed` for a file with a syntax error, and publish the error" in {
        val file = project("syntax error", "method m( {\n")
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "ParsingFailed"
        diagnosticOf(ide, file, from, "Parse error")
      }

      "answer `TypecheckingFailed` for a file with a type error, and publish the error" in {
        val file = project("type error", "method m() {\n  var x: Int := true\n}\n")
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
        diagnosticBeforeAnswer(ide, file, from, "incompatible type")
      }

      "answer `TypecheckingFailed` for a file with a consistency error, and publish the error" in {
        val file = project("consistency error", inconsistent)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
        diagnosticBeforeAnswer(ide, file, from, "Consistency error")
      }

      "answer `TypecheckingFailed` for a consistency error that an edit has introduced" in {
        val file = project("consistency error by edit", verifying)
        open(ide, file)
        var from = ide.mark
        edit(ide, file, inconsistent)
        diagnosticOf(ide, file, from, "Consistency error")
        // the `Verify` uses the parse of the edit, which has no program
        from = ide.mark
        ide.verify(file)
        verdictOf(ide, file, from) shouldBe "TypecheckingFailed"
      }

      "verify a file with an import, report an error typed into the imported file for that file, and verify again once it is taken out" in {
        val lib = write("import/lib.vpr", "function f(): Int { 1 }\n")
        val root = write("import/root.vpr", "import \"lib.vpr\"\nmethod m() {\n  assert f() == 1\n}\n")
        open(ide, root)
        var from = ide.mark
        ide.verify(root)
        verdictOf(ide, root, from) shouldBe "Success"
        ide.awaitQuiet()

        open(ide, lib)
        from = ide.mark
        edit(ide, lib, "function f(): Int { true }\n")
        diagnosticOf(ide, lib, from, "incompatible type")
        shownDiagnostics(ide, root) shouldBe empty

        from = ide.mark
        edit(ide, lib, "function f(): Int { 1 }\n")
        shownDiagnostics(ide, lib) shouldBe empty
        from = ide.mark
        ide.verify(root)
        verdictOf(ide, root, from) shouldBe "Success"
      }
    }

    "a file is open" should {

      "answer requests for its symbols and for a definition from its last parse, also after an edit" in {
        val text = "function f(x: Int): Int { x + 1 }\n\nmethod m(a: Int) returns (b: Int)\n{\n  b := f(a)\n}\n"
        val file = project("symbols", text)
        open(ide, file)
        // Opening a file does not parse it; the first request does, and its answer can overtake
        // the storing of the parse result. So the test asks until it is stored.
        eventually("the symbols of the opened file")(ide.symbolNames(file) == Seq("f", "x", "m", "a", "b"))
        // the use of `f` in the body of `m`:
        ide.definitionsAt(file, line = 4, character = 7) shouldBe Seq((uriOf(file), 0))

        edit(ide, file, "// one line more\n" + text.replace("function f(", "function g(").replace("f(a)", "g(a)"))
        ide.symbolNames(file) shouldBe Seq("g", "x", "m", "a", "b")
        ide.definitionsAt(file, line = 5, character = 7) shouldBe Seq((uriOf(file), 1))
      }

      "publish a syntax error that is typed into it, and take it back when the error is corrected, without `Verify`" in {
        val file = project("typing", verifying)
        open(ide, file)
        shownDiagnostics(ide, file) shouldBe empty

        val from = ide.mark
        edit(ide, file, verifying.replace("returns (y: Int)", "returns (y: Int"))
        shownDiagnostics(ide, file).size shouldBe 1
        shownDiagnostics(ide, file).head should include("Parse error")

        edit(ide, file, verifying)
        shownDiagnostics(ide, file) shouldBe empty
        // an edit is parsed and not verified:
        answersOf(ide, file, from) shouldBe empty
      }
    }

    "a verification is running" should {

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
        beforeVerdict.last.state shouldBe "PostProcessing"
      }

      "stop it on `StopVerification`, and say that the file is no longer verified" in {
        val file = project("stopped", endless)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        backendRuns(ide, from)
        server.runsSolver shouldBe true
        ide.stop(file) shouldBe Some(true)
        stoppedNotice(ide, file, from)
        eventually("the verifier has gone", 10000)(!server.runsSolver)
        ide.awaitQuiet(quietMs = 1500)
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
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
      }
    }

    "a verification has been stopped or replaced" should {

      "answer the `Verify` that replaces a running verification of the same file, and only that one" in {
        // the end of the replaced verification must not be taken for an end of the new one: the IDE
        // would get a second answer, and it could be `Success` for a text that does not verify
        val file = project("replaced", endless)
        open(ide2, file)
        val from = ide2.mark
        ide2.verify(file)
        backendRuns(ide2, from)
        ide2.verify(file, text = Some(failing))
        verdictOf(ide2, file, from)
        ide2.awaitQuiet(quietMs = 1500)
        answersOf(ide2, file, from) shouldBe Seq("VerificationFailed")
        val shown = shownDiagnostics(ide2, file)
        shown.size shouldBe 1
        shown.head should include("Postcondition of m might not hold")
      }

      "answer a `Verify` that follows a `StopVerification` at once with its own verdict only" in {
        // what the stopped verification still sends must not be taken for the new one's
        val file = project("verified again", endless)
        open(ide2, file)
        val before = ide2.mark
        ide2.verify(file)
        backendRuns(ide2, before)
        ide2.stop(file) shouldBe Some(true)
        val from = ide2.mark
        ide2.verify(file, text = Some(verifying))
        verdictOf(ide2, file, from)
        ide2.awaitQuiet(quietMs = 1500)
        answersOf(ide2, file, from) shouldBe Seq("Success")
        shownDiagnostics(ide2, file) shouldBe empty
      }
    }

    "a file is still being parsed for its verification" should {

      "give the verdict of a corrected text that is verified after a stop" in {
        // the first text has a type error, and nothing of its parse may reach the second run
        val file = project("corrected", slowToParse(9, "method m() {\n  var x: Int := true\n}\n"))
        open(ide, file)
        var from = ide.mark
        ide.verify(file)
        parseStarted(ide, from)
        Thread.sleep(500)
        // with three pool threads the answer comes only when the parser has returned
        ide.stop(file, timeoutMs = 60000) shouldBe Some(true)
        Thread.sleep(500)

        from = ide.mark
        ide.verify(file, text = Some(verifying))
        verdictOf(ide, file, from) shouldBe "Success"
        ide.awaitQuiet()
        shownDiagnostics(ide, file) shouldBe empty
      }

      "not verify it when it is closed" in {
        // a verification of this program would not end, so that its verifier would still be there
        val text = slowToParse(9, endless)
        eventually("no verifier is left from the tests before", 10000)(!server.runsSolver)
        val parseTime = parseTimeOf(ide, "closed while parsed", text)
        val file = project("closed while parsed", text)
        open(ide, file)
        val from = ide.mark
        ide.verify(file)
        parseStarted(ide, from)
        Thread.sleep(500)
        ide.close(file)
        Thread.sleep(parseTime * 3 / 2 + 2000) // the parse has ended by now
        server.runsSolver shouldBe false
        ide.awaitQuiet()
        ide.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
      }

      "give another file its own verdict when that one is verified instead" in {
        val text = slowToParse(9, failing)
        val parseTime = parseTimeOf(ide, "given up", text)
        val first = project("given up", text)
        val other = project("verified instead", verifying)
        open(ide, first)
        open(ide, other)
        val from = ide.mark
        ide.verify(first)
        parseStarted(ide, from)
        Thread.sleep(500)
        ide.verify(other)
        verdictOf(ide, other, from) shouldBe "Success"
        Thread.sleep(parseTime * 3 / 2 + 2000) // the parse of the first file has ended by now
        ide.awaitQuiet(quietMs = 1500)
        shownDiagnostics(ide, other) shouldBe empty
        // the first file's verification is given up for the other one
        ide.events(from).collect { case s: StateChange if s.isResult && s.uri.contains(uriOf(first)) => s } shouldBe empty
      }

      "not verify the file after a `StopVerification`" in {
        // a verification of this program would not end, so that its verifier would still be there
        val text = slowToParse(9, endless)
        eventually("no verifier is left from the tests before", 10000)(!server2.runsSolver)
        val parseTime = parseTimeOf(ide2, "stopped while parsed", text)
        val file = project("stopped while parsed", text)
        open(ide2, file)
        val from = ide2.mark
        ide2.verify(file)
        parseStarted(ide2, from)
        Thread.sleep(500)
        // with three pool threads the answer comes only when the parser has returned
        ide2.stop(file, timeoutMs = 60000) shouldBe Some(true)
        Thread.sleep(parseTime * 3 / 2 + 2000) // the parse has ended by now
        server2.runsSolver shouldBe false
        ide2.awaitQuiet()
        ide2.events(from).collect { case s: StateChange if s.isResult => s } shouldBe empty
      }
    }

    "a `Verify` cannot be carried out" should {

      "answer it when the parser throws" in {
        // without an answer the IDE would wait for its timeout
        val file = project("parser throws", verifying)
        open(ide2, file)
        val from = ide2.mark
        ide2.verify(file, customArgs = "--disableCaching --plugin no.such.Plugin")
        val answer = ide2.await("the answer", from, timeoutMs = 10000) {
          case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s
        }
        answer.success shouldBe "Error"
        answer.error should not be empty // the reason, which the IDE shows
        // the error itself has been published by then
        ide2.events(from).takeWhile(_ != answer).collect { case d: Diagnostics if d.uri == uriOf(file) && d.items.nonEmpty => d } should not be empty
        ide2.awaitQuiet()
        answersOf(ide2, file, from).size shouldBe 1
      }

      "say that the verification was not started when the file is no longer on disk, and leave its diagnostics" in {
        val file = project("gone from disk", "method m() {\n  var x: Int := true\n}\n")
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
      }

      "carry out a later `Verify` of a file whose verification was refused because the server was busy" in {
        // the refused verification leaves a parse on record, which the later `Verify` uses
        // two IDEs hold four pool threads, so this is true only of a server with more than four
        val server = startServer("one-job", "--serverMode", "LSP", "--maximumActiveJobs", "1", "--nThreads", "8")
        val busy = connect(server)
        val other = connect(server)
        try {
          val long = project("keeps the server busy", endless)
          val file = project("refused", verifying)
          open(busy, long)
          var from = busy.mark
          busy.verify(long)
          backendRuns(busy, from)

          open(other, file)
          from = other.mark
          other.verify(file)
          other.await("the refusal", from, timeoutMs = 20000) { case n: NotStarted if n.uri == uriOf(file) => n }

          busy.stop(long) shouldBe Some(true)
          // the place is free when the stopped verification has ended, which nothing tells a client
          eventually("a `Verify` that is carried out", 20000) {
            from = other.mark
            other.verify(file)
            other.await("an answer", from, timeoutMs = 20000) {
              case s: StateChange if s.isResult && s.uri.contains(uriOf(file)) => s.success shouldBe "Success"; true
              case n: NotStarted if n.uri == uriOf(file) => Thread.sleep(200); false
            }
          }
        } finally {
          busy.close()
          other.close()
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
            open(client, file)
            val from = client.mark
            client.edit(file, verifying + "\n")
            client.await(s"the result of the parse of file $i", from, timeoutMs = if (i == 1) 120000 else 10000) {
              case u: Unhandled if u.msgType == "ast_construction_result" => u
            }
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

      "answer a `StopVerification` during a parse within a second" in {
        // The stop does not wait for the parser. With three threads the answer, which needs a pool
        // thread, comes when the parser has returned.
        val server = startServer("four-threads", "--serverMode", "LSP", "--singleClient", "--nThreads", "4")
        val client = connect(server)
        try {
          val file = project("stopped at once", slowToParse(10, verifying))
          open(client, file)
          val from = client.mark
          client.verify(file)
          parseStarted(client, from, timeoutMs = 120000)
          Thread.sleep(500)
          client.stop(file, timeoutMs = 1000) shouldBe Some(true)
        } finally {
          client.close()
        }
      }
    }

    "it has three threads" should {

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
        } finally {
          client.close()
        }
      }
    }

    "the IDE sends `shutdown` while a file is being parsed for its verification" should {

      "answer within three seconds, although the parser takes longer" in {
        // the IDE waits three seconds for this answer; the server gives the verifications two to stop
        val server = startServer("shutdown", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        try {
          val file = project("shut down", slowToParse(10, verifying))
          open(client, file)
          val from = client.mark
          client.verify(file)
          parseStarted(client, from, timeoutMs = 120000)
          Thread.sleep(500)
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

    "the IDE goes away while a large file's parse result is being stored" should {

      "end with exit code 0" in {
        // storing the result takes longer than the second that the server's shutdown waits
        val server = startServer("left-while-storing", Seq("--serverMode", "LSP", "--singleClient") ++ roomy: _*)
        val client = connect(server)
        val text = (1 to 6000).map(i => s"method m$i(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n").mkString
        val file = project("large", text)
        open(client, file)
        val from = client.mark
        client.edit(file, text + "\n")
        // storing a parse result begins with this request to the IDE
        client.await("the request to set the project up", from, timeoutMs = 180000) {
          case r: ServerRequest if r.method == "SetupProject" => r
        }
        client.close()
        try server.awaitExit(20000) shouldBe Some(0) finally server.destroy()
      }
    }
  }
}

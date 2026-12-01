// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.io.IOException
import java.net.{Inet4Address, InetSocketAddress, NetworkInterface, Socket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

import com.google.gson.JsonParser

import scala.jdk.CollectionConverters._

/** Tests of the HTTP mode that know nothing about the server's code. Each server under test is a
  * process of its own, started with command-line options like any ViperServer, and the tests talk
  * to the port it prints, with the HTTP client of the JDK.
  *
  * The suite describes what a client of the HTTP mode can rely on, so that the code behind the
  * port can be replaced. Most tests pin behaviour the server has today. A test marked
  * `wantedButNotYet` describes behaviour that is wanted and that the server does not have yet;
  * each of them says what the server does today.
  *
  * Every verification is Silicon's. One that has to last until a test ends it verifies the
  * program `endless`, and a parse that has to last is that of `slowToParse`.
  */
class HttpBlackBoxTests extends BlackBoxSuite {

  import Http._

  /** the server most tests use. It is given more room than the default: a server with default
    * options accepts three requests in its life (issue #375). */
  private var mainServer: ServerProcess = _
  /** a server that accepts one request at a time */
  private var smallServer: ServerProcess = _
  /** two servers with default options */
  private var defaultServerA: ServerProcess = _
  private var defaultServerB: ServerProcess = _
  /** a server for the stream that is opened when the suite starts */
  private var silentServer: ServerProcess = _

  private var verified: Path = _
  private var failing: Path = _
  private var parseError: Path = _
  private var typeError: Path = _
  private var endlessFile: Path = _
  /** its parse takes 10 s on the machine this was written on */
  private var slowParse: Path = _

  /** opened when the suite starts and not touched before the suite's last test */
  private var silentStream: Response = _
  private var silentId: Int = _
  private var silentSince: Long = _

  private def port: Int = mainServer.port

  override def beforeAll(): Unit = {
    super.beforeAll()
    verified = write("verified.vpr", "method m(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n")
    failing = write("failing.vpr", "method m(x: Int) returns (y: Int)\n  ensures y == x + 1\n{\n  y := x\n}\n")
    parseError = write("parse_error.vpr", "method m( {\n")
    typeError = write("type_error.vpr", "method m() {\n  var x: Int := true\n}\n")
    endlessFile = write("endless.vpr", endless)
    slowParse = write("slow_parse.vpr", slowToParse(10, "method m() {}\n"))

    mainServer = startServer("main", "--maximumActiveJobs", "1000")
    smallServer = startServer("small", "--maximumActiveJobs", "1")
    defaultServerA = startServer("default-a")
    defaultServerB = startServer("default-b")
    silentServer = startServer("silent")
    Seq(mainServer, smallServer, defaultServerA, defaultServerB, silentServer).foreach(_.port) // waits for each start-up line

    warmUp(mainServer, silicon(verified))
    warmUp(silentServer, silicon(verified))

    // after the result of `quick`, the verification of `endless` reports nothing more
    silentId = submit(silentServer.port, silicon(endlessFile))
    silentStream = openStream(silentServer.port, silentId)
    silentStream.readUntil(running, timeoutMs = 120000)
    silentSince = System.currentTimeMillis()
  }

  override def afterAll(): Unit = {
    Option(silentStream).foreach(_.close())
    super.afterAll()
  }

  // ---------------------------------------------------------------------------------------------
  // helpers

  /** the `arg` of a request for Silicon as `client.py` builds it: backend, options, quoted path */
  private def silicon(file: Path, options: String*): String =
    (Seq("silicon", "--disableCaching") ++ options :+ quoted(file)).mkString(" ")

  /** `POST /verify` with the body that `client.py` of `viperproject/viper_client` sends */
  private def postVerify(port: Int, arg: String): Response = postBody(port, s"""{"arg": ${jsonString(arg)}}""")

  private def postBody(port: Int, body: String, contentType: Option[String] = Some("application/json")): Response =
    request(port, "POST", "/verify", contentType.map("Content-Type" -> _).toSeq, Some(body.getBytes(UTF_8)))

  private val Accepted = """\{"ast_id":(\d+),"id":(\d+)\}""".r

  /** posts a request that the server has to accept, and returns its id */
  private def submit(port: Int, arg: String): Int = {
    val reply = postVerify(port, arg)
    reply.status shouldBe 200
    reply.text match {
      case Accepted(astId, id) =>
        astId shouldBe id
        id.toInt
      case other => fail(s"the request was not accepted: $other")
    }
  }

  /** `GET /verify/<id>`, read to its end */
  private def fetch(port: Int, id: Int, timeoutMs: Long = 60000): Response = get(port, s"/verify/$id", timeoutMs)

  /** a complete result stream's lines */
  private def linesOf(stream: Response): Seq[String] = {
    stream.status shouldBe 200
    stream.header("Transfer-Encoding").map(_.toLowerCase) shouldBe Some("chunked")
    stream.header("Content-Type") shouldBe Some("application/json")
    stream.ending shouldBe Complete
    stream.text.split("\n", -1).toSeq
  }

  private def doesNotExist(id: Int): String = s"""{"msg":"The verification job #$id does not exist."}"""

  private def messageOfType(msgType: String): String = s""","msg_type":"$msgType"}"""

  private val firstLine = """{"msg_body":{"text":"Viper AST Constructor"},"msg_type":"copyright_report"}"""

  private def overallResult(status: String, verifier: String): String =
    s""""kind":"overall","status":"$status","verifier":"$verifier"},"msg_type":"verification_result"}"""

  /** the running times a stream reports differ from run to run */
  private def withoutTimes(text: String): String = text.replaceAll(""""time":\d+""", """"time":0""")

  /** sends `GET /verify/<id>` and returns when the status line and the headers are there */
  private def openStream(port: Int, id: Int): Response = open(port, "GET", s"/verify/$id", timeoutMs = 60000)

  /** in the stream of a request for `endless`: the backend runs, and has verified `quick` */
  private val running = """"kind":"for_entity""""

  private def interrupted(id: Int): String = s"""{"msg":"ver_id_$id has been successfully interrupted."}"""

  /** Runs `test` with the id and the stream of a request for `endless` whose backend runs. The
    * request is discarded afterwards, because its verification would not end otherwise.
    */
  private def withEndless(port: Int)(test: (Int, Response) => Unit): Unit = {
    val id = submit(port, silicon(endlessFile))
    val stream = openStream(port, id)
    try {
      stream.readUntil(running)
      test(id, stream)
    } finally {
      try get(port, s"/discard/$id") catch { case _: IOException => } // the server may have gone
      stream.close()
    }
  }

  /** The first verification of a server. Today a `GET /verify/<id>` is answered with 503 when the
    * file's parse takes longer than 5 s, which only the first parse of a cold JVM does. This is
    * the one place that tries again; every test after it takes a 503 as a failure.
    */
  private def warmUp(server: ServerProcess, arg: String): Response = {
    val id = submit(server.port, arg)
    val deadline = System.currentTimeMillis() + 120000
    var reply = fetch(server.port, id)
    while (reply.status == 503 && System.currentTimeMillis() < deadline) reply = fetch(server.port, id)
    reply.status shouldBe 200
    reply
  }

  // ---------------------------------------------------------------------------------------------

  "A ViperServer in HTTP mode" when {

    "it starts" should {

      "print one line that names the port it chose, and answer on that port" in {
        mainServer.output.count(line => ServerProcess.httpStartUpLine.matches(line)) shouldBe 1
        get(port, "/cache/flush").status shouldBe 200
        request(port, "GET", "/cache/flush", host = "localhost").status shouldBe 200
      }

      "use the port it is given" in {
        val free = { val s = new java.net.ServerSocket(0); try s.getLocalPort finally s.close() }
        val server = startServer("port", "-p", free.toString)
        server.port shouldBe free
        get(free, "/cache/flush").status shouldBe 200
        server.destroy()
      }

      "listen on the loopback interface only" in {
        val others = NetworkInterface.getNetworkInterfaces.asScala.toSeq
          .filter(i => i.isUp && !i.isLoopback)
          .flatMap(_.getInetAddresses.asScala)
          .collect { case a: Inet4Address => a }
        if (others.isEmpty) cancel("this machine has no other interface")
        others.foreach { address =>
          val socket = new Socket()
          try {
            intercept[IOException](socket.connect(new InetSocketAddress(address, port), 2000))
          } finally {
            socket.close()
          }
        }
      }
    }

    "it gets a `POST /verify`" should {

      "answer with the ids of the new request" in {
        val reply = postVerify(port, silicon(verified))
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.header("Content-Length") shouldBe Some(reply.body.length.toString)
        reply.text should fullyMatch regex Accepted
      }

      "count the ids up by one, and use up no id for a request it refuses" in {
        val first = submit(port, silicon(verified))
        postVerify(port, silicon(dir.resolve("no_such_file.vpr"))).text shouldBe """{"msg":"File not found"}"""
        postBody(port, "{}").status shouldBe 400
        postBody(port, s"""{"arg": ${jsonString(silicon(verified))}}""", contentType = Some("text/plain")).status shouldBe 415
        submit(port, silicon(verified)) shouldBe first + 1
      }

      "refuse a file that does not exist, a directory, and a request without a file" in {
        for (arg <- Seq(silicon(dir.resolve("no_such_file.vpr")), silicon(dir), "silicon")) {
          val reply = postVerify(port, arg)
          reply.status shouldBe 200
          reply.header("Content-Type") shouldBe Some("application/json")
          reply.text shouldBe """{"msg":"File not found"}"""
        }
      }

      "refuse a request without a backend" in {
        val reply = postVerify(port, quoted(verified))
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.text shouldBe """{"msg":"Invalid arguments for backend."}"""
      }

      "accept a body only as `application/json`" in {
        // This check keeps a web page from starting a verification: a browser sends a `text/plain`
        // or form-encoded POST to localhost from any site without asking first.
        val body = s"""{"arg": ${jsonString(silicon(dir.resolve("no_such_file.vpr")))}}"""
        def refusal(contentType: String) = s"The request's Content-Type $contentType is not supported. Expected:\napplication/json"
        for ((sent, named) <- Seq(
          None -> "[application/octet-stream]",
          Some("text/plain") -> "[text/plain]",
          Some("application/x-www-form-urlencoded") -> "[application/x-www-form-urlencoded]",
          Some("text/json") -> "[text/json]")) {
          val reply = postBody(port, body, sent)
          withClue(s"Content-Type $sent: ") {
            reply.status shouldBe 415
            reply.header("Content-Type") shouldBe Some("text/plain; charset=UTF-8")
            reply.text shouldBe refusal(named)
          }
        }
        for (sent <- Seq("application/json; charset=utf-8", "Application/JSON")) {
          withClue(s"Content-Type $sent: ") {
            postBody(port, body, Some(sent)).text shouldBe """{"msg":"File not found"}"""
          }
        }
      }

      "answer 400 and say what is wrong with a body that is not the expected JSON" in {
        for ((body, complaint) <- Seq(
          """{"arg": "silicon""" -> "Unexpected end-of-input at input index 16 (line 1, position 17), expected '\"':\n{\"arg\": \"silicon\n                ^\n",
          "" -> "Unexpected end-of-input at input index 0 (line 1, position 1), expected JSON Value:\n\n^\n",
          "{}" -> "Object is missing required member 'arg'",
          """{"arg": 5}""" -> "Expected String as JsString, but got 5")) {
          val reply = postBody(port, body)
          withClue(s"body `$body`: ") {
            reply.status shouldBe 400
            reply.header("Content-Type") shouldBe Some("text/plain; charset=UTF-8")
            reply.text shouldBe s"The request content was malformed:\n$complaint"
          }
        }
      }

      "answer 500 to an empty `arg`" in {
        for (arg <- Seq("", "   ")) {
          val reply = postVerify(port, arg)
          reply.status shouldBe 500
          reply.text shouldBe "There was an internal server error."
        }
      }

      "accept a body of 8 MB and refuse a larger one with 413" in {
        val limit = 8 * 1024 * 1024
        def bodyOf(size: Int): Array[Byte] = {
          val start = s"""{"arg": ${jsonString(silicon(dir.resolve("no_such_file.vpr")))}"""
          val bytes = (start + " " * (size - start.length - 1) + "}").getBytes(UTF_8)
          bytes.length shouldBe size
          bytes
        }
        def post(size: Int, chunked: Boolean): Response =
          request(port, "POST", "/verify", Seq("Content-Type" -> "application/json"), Some(bodyOf(size)), chunked)
        val tooLarge = "The request content was malformed:\nEntityStreamSizeException: incoming entity size (%s) " +
          s"exceeded size limit ($limit bytes)! This may have been a parser limit (set via " +
          "`akka.http.[server|client].parsing.max-content-length`), a decoder limit (set via " +
          "`akka.http.routing.decode-max-size`), or a custom limit set with `withSizeLimit`."

        post(limit, chunked = false).text shouldBe """{"msg":"File not found"}"""
        post(limit, chunked = true).text shouldBe """{"msg":"File not found"}"""

        val announced = post(limit + 1, chunked = false)
        announced.status shouldBe 413
        announced.text shouldBe tooLarge.format((limit + 1).toString)
        // a chunked body does not say how long it is
        val streamed = post(limit + 1, chunked = true)
        streamed.status shouldBe 413
        streamed.text shouldBe tooLarge.format("while streaming")
      }
    }

    "it gets a request for something else" should {

      "answer 404 to a path it does not know and to an id that is not a non-negative integer" in {
        for (path <- Seq("/", "/nonexistent", "/verify/", "/verify/0/", "/verify/0/extra", "/verifyfoo", "/VERIFY/0",
          "/exit/", "/cache", "/cache/flush/", "/ast", "/discard",
          "/verify/-1", "/verify/abc", "/verify/1.5", "/verify/99999999999", "/discard/-1", "/ast/abc")) {
          val reply = get(port, path)
          withClue(s"GET $path: ") {
            reply.status shouldBe 404
            reply.header("Content-Type") shouldBe Some("text/plain; charset=UTF-8")
            reply.text shouldBe "The requested resource could not be found."
          }
        }
      }

      "read an id as a number" in {
        get(port, "/verify/007").text shouldBe doesNotExist(7)
        get(port, "/verify/%37").text shouldBe doesNotExist(7)
        get(port, "/verify/2147483647").text shouldBe doesNotExist(2147483647)
      }

      "say that an id it does not know does not exist" in {
        for (path <- Seq("/verify/12345", "/discard/12345", "/ast/12345")) {
          val reply = get(port, path)
          withClue(s"GET $path: ") {
            reply.status shouldBe 200
            reply.header("Content-Type") shouldBe Some("application/json")
            reply.text shouldBe doesNotExist(12345)
          }
        }
      }

      "answer 405 to any other method than the one a path is for, and do nothing" in {
        val id = submit(port, silicon(verified))
        for ((method, path, allowed) <- Seq(
          ("POST", s"/verify/$id", "GET"), ("DELETE", s"/verify/$id", "GET"), ("PUT", s"/verify/$id", "GET"),
          ("POST", s"/discard/$id", "GET"), ("DELETE", s"/discard/$id", "GET"),
          ("POST", "/exit", "GET"), ("DELETE", "/exit", "GET"), ("POST", "/cache/flush", "GET"),
          ("GET", "/verify", "POST"), ("PUT", "/verify", "POST"), ("DELETE", "/verify", "POST"))) {
          val reply = request(port, method, path)
          withClue(s"$method $path: ") {
            reply.status shouldBe 405
            reply.header("Allow") shouldBe Some(allowed)
            reply.header("Content-Type") shouldBe Some("text/plain; charset=UTF-8")
            reply.text shouldBe s"HTTP method not allowed, supported methods: $allowed"
          }
        }
        val head = request(port, "HEAD", s"/verify/$id")
        head.status shouldBe 405
        head.header("Allow") shouldBe Some("GET")
        // none of them has fetched or discarded the request, and the server is still there:
        linesOf(fetch(port, id)).last should endWith(overallResult("success", "silicon"))
      }

      "flush the cache on `GET /cache/flush`" in {
        val reply = get(port, "/cache/flush")
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.text shouldBe """{"msg":"The cache has been flushed successfully."}"""
      }
    }

    "it gets a `GET /verify/<id>`" should {

      "send the result as a chunked stream of JSON lines: the parse's, then the backend's, then the overall result" in {
        val stream = fetch(port, submit(port, silicon(verified)))
        stream.status shouldBe 200
        stream.header("Transfer-Encoding").map(_.toLowerCase) shouldBe Some("chunked")
        stream.header("Content-Type") shouldBe Some("application/json")
        stream.header("Content-Length") shouldBe None
        stream.ending shouldBe Complete

        // UTF-8, one JSON object per line; the newline separates two messages, so there is none
        // at the end
        new String(stream.body, UTF_8).getBytes(UTF_8) shouldBe stream.body
        stream.text should not endWith "\n"
        val lines = withoutTimes(stream.text).split("\n", -1).toSeq
        lines.foreach { line =>
          val message = JsonParser.parseString(line)
          withClue(s"$line: ") {
            message.isJsonObject shouldBe true
            message.getAsJsonObject.keySet.asScala shouldBe Set("msg_body", "msg_type")
          }
        }

        val parsed = """{"msg_body":{"details":{"time":0},"status":"success"},"msg_type":"ast_construction_result"}"""
        lines.head shouldBe firstLine
        lines.count(_ == parsed) shouldBe 1
        lines.indexOf(parsed) should be < lines.indexWhere(_.endsWith(messageOfType("verification_result")))
        lines.last shouldBe
          """{"msg_body":{"details":{"time":0},"kind":"overall","status":"success","verifier":"silicon"},"msg_type":"verification_result"}"""
      }

      "send each line when it is produced, not when the verification has ended" in {
        val id = submit(port, silicon(endlessFile))
        val stream = openStream(port, id)
        try {
          stream.status shouldBe 200
          // these lines arrive while the verification cannot end
          stream.readUntil(firstLine)
          stream.readUntil(running)
        } finally {
          get(port, s"/discard/$id")
          stream.close()
        }
      }

      "end the stream of a program that verifies with the overall result" in {
        val lines = linesOf(fetch(port, submit(port, silicon(verified))))
        lines.head shouldBe firstLine
        lines.count(_.endsWith(messageOfType("verification_result"))) shouldBe 2
        lines.filter(_.contains(""""kind":"for_entity"""")).foreach(_ should include(""""status":"success""""))
        withoutTimes(lines.last) shouldBe
          """{"msg_body":{"details":{"time":0},"kind":"overall","status":"success","verifier":"silicon"},"msg_type":"verification_result"}"""
      }

      "end the stream of a program that does not verify with the overall result and its errors" in {
        val lines = linesOf(fetch(port, submit(port, silicon(failing))))
        lines.head shouldBe firstLine
        lines.last should startWith("""{"msg_body":{"details":{"result":{"errors":[{""")
        lines.last should include(""""tag":"postcondition.violated:assertion.false"""")
        lines.last should endWith(overallResult("failure", "silicon"))
      }

      "end the stream of a file with a syntax error with the parse result" in {
        val lines = linesOf(fetch(port, submit(port, silicon(parseError))))
        lines.size shouldBe 2
        lines.head shouldBe firstLine
        lines.last should startWith("""{"msg_body":{"details":{"result":{"errors":[{""")
        lines.last should include(""""tag":"parser.error"""")
        lines.last should endWith(""""status":"failure"},"msg_type":"ast_construction_result"}""")
      }

      "end the stream of a file with a type error after the parse result with a `pprogram` line" in {
        val lines = linesOf(fetch(port, submit(port, silicon(typeError))))
        lines.size shouldBe 4
        lines.head shouldBe firstLine
        lines(1) should endWith(messageOfType("warnings_during_parsing"))
        lines(2) should include(""""tag":"typechecker.error"""")
        lines(2) should endWith(""""status":"failure"},"msg_type":"ast_construction_result"}""")
        lines.last shouldBe """{"msg_body":false,"msg_type":"pprogram"}"""
      }

      "end the stream of a request for a backend it does not know with an exception report" in {
        val lines = linesOf(fetch(port, submit(port, s"nobackend ${quoted(verified)}")))
        lines.head shouldBe firstLine
        lines.last should startWith("""{"msg_body":{"message":"Verification backend (<: SilFrontend) `nobackend` could not be found.","stacktrace":[""")
        lines.last should endWith(messageOfType("exception_report"))
      }

      "answer with one JSON object instead of a stream when the parse threw" in {
        // a plugin that cannot be loaded makes the parser throw
        val id = submit(port, silicon(verified, "--plugin", "no.such.Plugin"))
        val reply = fetch(port, id)
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.header("Content-Length") shouldBe Some(reply.body.length.toString)
        reply.text should startWith(s"""{"msg":"The verification job #$id resulted in a terrible error: """)
        reply.text should endWith(""""}""")
      }

      "forget a request whose parse threw once that has been reported" in wantedButNotYet {
        // today every later GET gets the same reply, and the request keeps its place for good
        val id = submit(port, silicon(verified, "--plugin", "no.such.Plugin"))
        fetch(port, id).text should include("terrible error")
        eventually("the request is forgotten", 5000)(fetch(port, id).text == doesNotExist(id))
      }

      "say that a request does not exist once its result has been fetched to the end" in {
        val id = submit(port, silicon(verified))
        linesOf(fetch(port, id))
        // the server forgets the request just after it has sent the last byte
        eventually("the request is forgotten")(fetch(port, id).text == doesNotExist(id))
        get(port, s"/discard/$id").text shouldBe doesNotExist(id)
      }

      "tell a second reader of a request that it does not exist" in wantedButNotYet {
        // today the second reader gets a 200 and then a connection reset
        withEndless(port) { (id, _) =>
          val second = fetch(port, id, timeoutMs = 5000)
          second.status shouldBe 200
          second.text shouldBe doesNotExist(id)
        }
      }

      "answer although the file's parse takes longer than 5 s" in wantedButNotYet {
        // today: 503 after 5 s. A server of its own, which is ended with the test: nothing else
        // ends a parser
        val server = startServer("slow-parse-fetched")
        try {
          val id = submit(server.port, silicon(slowParse))
          linesOf(fetch(server.port, id, timeoutMs = 300000)).last should endWith(overallResult("success", "silicon"))
        } finally server.destroy()
      }
    }

    "it gets a `GET /ast/<id>`" should {

      "send the lines of the parse and leave the request's result alone" in wantedButNotYet {
        // today the result can no longer be fetched afterwards: the connection is reset
        val id = submit(port, silicon(verified))
        val parse = linesOf(get(port, s"/ast/$id"))
        parse.head shouldBe firstLine
        parse.last should endWith(messageOfType("program_definitions"))
        val lines = linesOf(fetch(port, id))
        lines.head shouldBe firstLine
        lines.last should endWith(overallResult("success", "silicon"))
      }
    }

    "it gets a `GET /discard/<id>`" should {

      "interrupt a running verification, whose stream then ends properly" in {
        withEndless(port) { (id, stream) =>
          val reply = get(port, s"/discard/$id")
          reply.status shouldBe 200
          reply.header("Content-Type") shouldBe Some("application/json")
          reply.text shouldBe interrupted(id)
          stream.ending shouldBe Complete
          eventually("the request is forgotten")(get(port, s"/discard/$id").text == doesNotExist(id))
        }
      }

      "drop a request that has not been fetched, without ever verifying it" in wantedButNotYet {
        // today the verification is started and interrupted, and one more fetch returns lines
        val id = submit(port, silicon(verified))
        Thread.sleep(1500) // this small file has been parsed by now
        get(port, s"/discard/$id").text shouldBe interrupted(id)
        fetch(port, id).text shouldBe doesNotExist(id)
      }

      "answer while the file is being parsed, without waiting for the parser, and end the request" in wantedButNotYet {
        // today: 503 after 5 s. A server of its own, which is ended with the test: nothing else
        // ends a parser
        val server = startServer("slow-parse-discarded")
        try {
          val id = submit(server.port, silicon(slowParse))
          val reply = get(server.port, s"/discard/$id", timeoutMs = 3000)
          reply.status shouldBe 200
          reply.text shouldBe interrupted(id)
          fetch(server.port, id).text shouldBe doesNotExist(id)
        } finally server.destroy()
      }
    }

    "several requests are waiting" should {

      "verify requests that are fetched together at the same time" in {
        val ids = Seq.fill(2)(submit(port, silicon(endlessFile)))
        val streams = ids.map(openStream(port, _))
        try {
          // both run before either can end
          streams.foreach(_.readUntil(running))
          ids.foreach(id => get(port, s"/discard/$id").text shouldBe interrupted(id))
          streams.foreach(_.ending shouldBe Complete)
        } finally {
          ids.foreach(id => get(port, s"/discard/$id"))
          streams.foreach(_.close())
        }
      }
    }

    "it has as many requests as `--maximumActiveJobs` allows" should {

      "refuse a `POST /verify` with the ids -1" in {
        postVerify(smallServer.port, silicon(verified)).text shouldBe """{"ast_id":0,"id":0}"""
        val reply = postVerify(smallServer.port, silicon(verified))
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.text shouldBe """{"ast_id":-1,"id":-1}"""
        get(smallServer.port, "/verify/-1").status shouldBe 404
      }

      "accept a fourth request with the default limit of three, once the earlier ones have been fetched (issue #375)" in wantedButNotYet {
        // today a request never gives its place back
        val server = defaultServerA
        warmUp(server, silicon(verified))
        for (_ <- 2 to 5) linesOf(fetch(server.port, submit(server.port, silicon(verified))))
      }

      "accept a fourth request after three whose files had a type error (issue #376)" in wantedButNotYet {
        val server = defaultServerB
        warmUp(server, silicon(typeError))
        for (_ <- 2 to 3) linesOf(fetch(server.port, submit(server.port, silicon(typeError))))
        linesOf(fetch(server.port, submit(server.port, silicon(verified))))
      }

      "refuse a request only while it is full, and never one that it has accepted" in wantedButNotYet {
        // today a request never gives its place back: after the warm-up and one more request this
        // server is full for good
        val server = startServer("two-places", "--maximumActiveJobs", "2")
        warmUp(server, silicon(verified))
        val port = server.port
        val refused = """{"ast_id":-1,"id":-1}"""

        // two requests fill the server: the next one is refused in its reply
        val a = submit(port, silicon(verified))
        val b = submit(port, silicon(endlessFile))
        postVerify(port, silicon(verified)).text shouldBe refused

        // a request that has ended makes room for another
        linesOf(fetch(port, a))
        val c = submit(port, silicon(verified))
        postVerify(port, silicon(verified)).text shouldBe refused

        // a request that is discarded makes room once its verification has stopped
        val streamB = openStream(port, b)
        try {
          streamB.readUntil(running)
          get(port, s"/discard/$b").text shouldBe interrupted(b)
          streamB.ending shouldBe Complete
          var d = -1
          eventually("a request is accepted after the discard", 5000) {
            postVerify(port, silicon(verified)).text match {
              case Accepted(_, id) => d = id.toInt; true
              case _ => false
            }
          }

          // a refused request has used up no id
          Seq(a, b, c, d) shouldBe Seq(a, a + 1, a + 2, a + 3)
          // what was accepted while the server was nearly full is carried out when it is fetched
          linesOf(fetch(port, c)).last should endWith(overallResult("success", "silicon"))
          linesOf(fetch(port, d)).last should endWith(overallResult("success", "silicon"))
        } finally {
          streamB.close()
        }
      }

      "answer a discard, a refused request and `/exit` within a second while a result is being fetched for each of its places" in wantedButNotYet {
        // today the server is full for good after the warm-up and one more request, so that it
        // never gets as far as two results that are fetched at the same time
        val server = startServer("two-streams", "--maximumActiveJobs", "2")
        warmUp(server, silicon(verified))
        val port = server.port
        def withinASecond[T](what: String)(action: => T): T = {
          val start = System.nanoTime()
          val result = action
          val took = (System.nanoTime() - start) / 1000000
          withClue(s"$what took $took ms. ") { took should be < 1000L }
          result
        }
        val ids = (1 to 2).map(_ => submit(port, silicon(endlessFile)))
        val streams = ids.map(openStream(port, _))
        try {
          streams.foreach(_.readUntil(running))
          withinASecond("the refusal")(postVerify(port, silicon(verified))).text shouldBe """{"ast_id":-1,"id":-1}"""
          withinASecond("the discard")(get(port, s"/discard/${ids.head}")).text shouldBe interrupted(ids.head)
          withinASecond("the exit")(get(port, "/exit")).text shouldBe """{"msg":"shutting down..."}"""
        } finally {
          streams.foreach(_.close())
        }
      }
    }

    "it gets a `GET /exit`" should {

      "answer `shutting down...` and end with exit code 0" in {
        val server = defaultServerA
        get(server.port, "/cache/flush").status shouldBe 200
        val reply = get(server.port, "/exit")
        reply.status shouldBe 200
        reply.header("Content-Type") shouldBe Some("application/json")
        reply.text shouldBe """{"msg":"shutting down..."}"""
        server.awaitExit(20000) shouldBe Some(0)
        intercept[IOException](get(server.port, "/cache/flush"))
      }

      "end also when a request has never been fetched" in wantedButNotYet {
        // today: 503 after 5 s, and the server stays
        val server = smallServer
        postVerify(server.port, silicon(verified)) // accepted or not, one request is waiting now
        val reply = get(server.port, "/exit", timeoutMs = 20000)
        reply.status shouldBe 200
        reply.text shouldBe """{"msg":"shutting down..."}"""
        server.awaitExit(20000) shouldBe Some(0)
      }

      "answer also when it is the first request of a server" in wantedButNotYet {
        // today the server exits before it has written the reply
        val server = startServer("first-exit")
        val reply = get(server.port, "/exit")
        reply.status shouldBe 200
        reply.text shouldBe """{"msg":"shutting down..."}"""
        server.awaitExit(20000) shouldBe Some(0)
      }
    }

    "nothing is sent for three quarters of a minute" should {

      "keep a silent stream open" in {
        // The stream was opened when the suite started. 45 s, because an HTTP server may close
        // what is idle after a time of its own: the JDK's does after 30 to 40 s unless it is told
        // not to.
        val wait = silentSince + 45000 - System.currentTimeMillis()
        if (wait > 0) Thread.sleep(wait)
        get(silentServer.port, s"/discard/$silentId").text shouldBe interrupted(silentId)
        silentStream.ending shouldBe Complete
      }
    }
  }
}

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import org.scalatest.{Assertion, BeforeAndAfterAll}
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import scala.jdk.CollectionConverters._

/** What the suites share that test a ViperServer from the outside: a directory for their files,
  * the server processes they start, and the marker for tests of behaviour that the server
  * does not have yet.
  */
trait BlackBoxSuite extends AnyWordSpec with Matchers with BeforeAndAfterAll {

  /** the suite's own directory. It is the real path, because a server may name a file by it. */
  protected var dir: Path = _
  private var servers = Vector[ServerProcess]()

  override def beforeAll(): Unit = {
    dir = Files.createTempDirectory("viperserver-blackbox-tests").toRealPath()
  }

  override def afterAll(): Unit = {
    servers.foreach(_.destroy())
    if (dir != null) {
      // as far as possible: on Windows a file that a process is just letting go of cannot be deleted
      Files.walk(dir).iterator().asScala.toSeq.reverse.foreach(p => try Files.deleteIfExists(p) catch { case _: java.io.IOException => })
    }
  }

  /** Starts a server that is ended when the suite ends. Its log file goes to the suite's
    * directory. */
  protected def startServer(name: String, options: String*): ServerProcess = {
    val server = ServerProcess.start(options ++ Seq("--logFile", dir.resolve(s"$name.log").toString))
    servers :+= server
    server
  }

  protected def write(name: String, content: String): Path = {
    val file = dir.resolve(name)
    Files.createDirectories(file.getParent)
    Files.write(file, content.getBytes(UTF_8))
  }

  protected def quoted(path: Path): String = "\"" + path + "\""

  /** A program with a method `slow` whose verification takes practically forever, whatever the
    * SMT solver does: Silicon explores both branches of every `if`, which gives the method 2^30
    * paths. The method `quick` is verified at once, so its result says that the backend runs.
    */
  protected val endless: String =
    "method quick(x: Int) returns (y: Int)\n  ensures y == x\n{\n  y := x\n}\n\n" +
      s"method slow(${(0 until 30).map(i => s"b$i: Bool").mkString(", ")})\n{\n  var x: Int := 0\n" +
      (0 until 30).map(i => s"  if (b$i) { x := x + 1 } else { x := x - 1 }\n").mkString +
      "  assert -30 <= x && x <= 30\n}\n"

  /** A text whose parse takes seconds, followed by `rest`: every macro uses the one before it
    * twice, and the parser needs about 3.5 times as long for every level more. On the machine
    * this was written on, 9 levels take 3 s and 10 levels take 10 s.
    */
  protected def slowToParse(levels: Int, rest: String): String =
    "define e0(x) (x + 1)\n" + (1 to levels).map(i => s"define e$i(x) (e${i - 1}(x) + e${i - 1}(x))\n").mkString +
      s"method expanded(a: Int) returns (b: Int)\n{\n  b := e$levels(a)\n}\n\n" + rest

  protected def eventually(what: String, timeoutMs: Long = 20000)(condition: => Boolean): Unit = {
    val deadline = System.currentTimeMillis() + timeoutMs
    while (!condition) {
      if (System.currentTimeMillis() > deadline) fail(s"not within $timeoutMs ms: $what")
      Thread.sleep(20)
    }
  }

  /** For behaviour that is wanted and that the server does not have yet. The body describes the
    * wanted behaviour and is run: while it fails, the test is reported as pending, and once it
    * passes, the test fails with the request to remove this marker.
    */
  protected def wantedButNotYet(body: => Unit): Assertion = pendingUntilFixed(body)
}

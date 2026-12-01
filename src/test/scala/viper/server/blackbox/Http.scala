// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, IOException, InputStream}
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import java.time.Duration

import scala.jdk.OptionConverters._

/** What the suite needs of the JDK's HTTP client: single requests, and responses that are read
  * piece by piece while the server is still writing them.
  */
object Http {

  private val client = HttpClient.newBuilder().version(HttpClient.Version.HTTP_1_1).build()

  /** How a body ended. */
  sealed trait Ending
  /** as HTTP wants it: all bytes of the announced length, or the terminating chunk */
  case object Complete extends Ending
  /** the connection was closed or reset before the body was complete */
  final case class Cut(how: String) extends Ending

  /** A response whose body is read by a thread of its own, so that a test can look at what has
    * arrived so far, wait for more, or give up.
    */
  final class Response private[Http](head: HttpResponse[InputStream]) {
    private val received = new ByteArrayOutputStream()
    private var ended: Option[Ending] = None

    private val reader = new Thread(() => {
      val ending = try {
        val buffer = new Array[Byte](8192)
        var n = head.body().read(buffer)
        while (n >= 0) {
          synchronized { received.write(buffer, 0, n); notifyAll() }
          n = head.body().read(buffer)
        }
        Complete
      } catch {
        case e: IOException => Cut(e.toString)
      }
      synchronized { ended = Some(ending); notifyAll() }
    }, "http-response-body")
    reader.setDaemon(true)
    reader.start()

    val status: Int = head.statusCode()
    def header(name: String): Option[String] = head.headers().firstValue(name).toScala

    def body: Array[Byte] = synchronized(received.toByteArray)
    /** the body so far, which every reply of ViperServer encodes as UTF-8 */
    def text: String = new String(body, UTF_8)

    private def await(what: String, timeoutMs: Long)(condition: => Boolean): Unit = synchronized {
      val deadline = System.currentTimeMillis() + timeoutMs
      while (!condition) {
        val remaining = deadline - System.currentTimeMillis()
        if (remaining <= 0) throw new AssertionError(s"$what did not come within $timeoutMs ms. The body so far:\n$text")
        wait(remaining)
      }
    }

    /** waits until the body contains `part`; fails if it ends first */
    def readUntil(part: String, timeoutMs: Long = 30000): Unit = {
      await(s"`$part`", timeoutMs)(text.contains(part) || ended.isDefined)
      if (!text.contains(part)) throw new AssertionError(s"the body ended without `$part`:\n$text")
    }

    /** waits for the end of the body and says how it ended */
    def ending(timeoutMs: Long): Ending = {
      await("the end of the body", timeoutMs)(ended.isDefined)
      synchronized(ended.get)
    }
    def ending: Ending = ending(60000)

    /** gives the response up, as a client that goes away */
    def close(): Unit = head.body().close()

    override def toString: String = s"$status ${head.headers().map()} $ending\n$text"
  }

  /** Sends a request and returns when the status line and the headers of the response are there.
    * A body with `chunked` set is sent without its length.
    */
  def open(port: Int, method: String, path: String, headers: Seq[(String, String)] = Seq.empty, body: Option[Array[Byte]] = None,
           chunked: Boolean = false, timeoutMs: Long = 30000, host: String = "127.0.0.1"): Response = {
    val publisher = body match {
      case None => HttpRequest.BodyPublishers.noBody()
      case Some(bytes) if chunked => HttpRequest.BodyPublishers.ofInputStream(() => new ByteArrayInputStream(bytes))
      case Some(bytes) => HttpRequest.BodyPublishers.ofByteArray(bytes)
    }
    val request = HttpRequest.newBuilder(URI.create(s"http://$host:$port$path")).method(method, publisher).timeout(Duration.ofMillis(timeoutMs))
    headers.foreach { case (name, value) => request.header(name, value) }
    new Response(client.send(request.build(), HttpResponse.BodyHandlers.ofInputStream()))
  }

  /** a request and its whole response */
  def request(port: Int, method: String, path: String, headers: Seq[(String, String)] = Seq.empty, body: Option[Array[Byte]] = None,
              chunked: Boolean = false, timeoutMs: Long = 30000, host: String = "127.0.0.1"): Response = {
    val response = open(port, method, path, headers, body, chunked, timeoutMs, host)
    response.ending(timeoutMs)
    response
  }

  def get(port: Int, path: String, timeoutMs: Long = 30000): Response = request(port, "GET", path, timeoutMs = timeoutMs)

  /** a JSON string literal */
  def jsonString(s: String): String = {
    val sb = new StringBuilder("\"")
    s.foreach {
      case '"' => sb ++= "\\\""
      case '\\' => sb ++= "\\\\"
      case '\n' => sb ++= "\\n"
      case '\r' => sb ++= "\\r"
      case '\t' => sb ++= "\\t"
      case c if c < 0x20 || c > 0x7e => sb ++= f"\\u${c.toInt}%04x"
      case c => sb += c
    }
    sb += '"'
    sb.toString
  }
}

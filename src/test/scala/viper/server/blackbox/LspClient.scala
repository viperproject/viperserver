// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2026 ETH Zurich.

package viper.server.blackbox

import java.net.{InetAddress, Socket}
import java.nio.file.Path
import java.util.concurrent.{CompletableFuture, Executors, TimeUnit, TimeoutException}

import com.google.gson.{JsonElement, JsonObject}
import org.eclipse.lsp4j._
import org.eclipse.lsp4j.jsonrpc.Launcher
import org.eclipse.lsp4j.jsonrpc.services.{JsonNotification, JsonRequest}
import org.eclipse.lsp4j.services.LanguageServer

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._

/** What a ViperServer in LSP mode offers beyond the Language Server Protocol, written down a
  * second time on purpose: the tests use none of the server's own classes, so that a change of
  * the protocol does not go unnoticed. Custom messages travel as plain JSON objects.
  */
trait ViperLanguageServer extends LanguageServer {
  @JsonRequest("GetVersion")
  def getVersion(request: JsonObject): CompletableFuture[JsonObject]

  @JsonNotification("Verify")
  def verify(params: JsonObject): Unit

  @JsonRequest("StopVerification")
  def stopVerification(request: JsonObject): CompletableFuture[JsonObject]
}

/** A scripted IDE: an LSP4J client that is connected to a ViperServer over a socket, does what a
  * test tells it, answers the server's requests the way the Viper IDE does, and keeps everything
  * the server sends in the order of arrival: its notifications, its requests, and its answers to
  * the requests of the test.
  */
final class LspClient(port: Int) extends AutoCloseable {

  import LspClient._

  private val socket = new Socket(InetAddress.getLoopbackAddress, port)
  private val startedAt = System.nanoTime()
  private val received = ArrayBuffer[Received]()
  private var logLines = 0
  private var requests = 0
  private val texts = mutable.Map[String, String]()
  private val versions = mutable.Map[String, Int]()

  // LSP4J reports the end of a connection with a stack trace, also when the test ends it
  private val quietLogger = java.util.logging.Logger.getLogger("org.eclipse.lsp4j.jsonrpc.json.StreamMessageProducer")
  quietLogger.setLevel(java.util.logging.Level.OFF)

  private def record(make: Long => Received): Unit = received.synchronized {
    received += make((System.nanoTime() - startedAt) / 1000000)
    received.notifyAll()
  }

  private def string(o: JsonObject, name: String): Option[String] =
    Option(o.get(name)).filterNot(_.isJsonNull).map(_.getAsString)

  private def number(o: JsonObject, name: String): Double =
    Option(o.get(name)).filterNot(_.isJsonNull).map(_.getAsDouble).getOrElse(-1)

  private def done[T](value: T): CompletableFuture[T] = CompletableFuture.completedFuture(value)

  /** What the server may call. This is not LSP4J's `LanguageClient`, because a Scala class that
    * implements it gets a second copy of each of that interface's default methods, which LSP4J
    * refuses. A call of anything that is not listed here is answered with an error.
    */
  private object ide {
    @JsonNotification("textDocument/publishDiagnostics")
    def publishDiagnostics(p: PublishDiagnosticsParams): Unit =
      record(Diagnostics(_, p.getUri, p.getDiagnostics.asScala.toSeq))

    @JsonNotification("window/showMessage")
    def showMessage(p: MessageParams): Unit = record(Other(_, "window/showMessage", p.getMessage))

    @JsonNotification("window/logMessage")
    def logMessage(p: MessageParams): Unit = if (p != null) received.synchronized { logLines += 1 }

    // the server asks the IDE to fetch these again when a parse has given it other data
    @JsonRequest("workspace/codeLens/refresh")
    def refreshCodeLenses(): CompletableFuture[JsonElement] = { record(ServerRequest(_, "workspace/codeLens/refresh", "")); done(null) }

    @JsonRequest("workspace/inlayHint/refresh")
    def refreshInlayHints(): CompletableFuture[JsonElement] = { record(ServerRequest(_, "workspace/inlayHint/refresh", "")); done(null) }

    @JsonRequest("workspace/semanticTokens/refresh")
    def refreshSemanticTokens(): CompletableFuture[JsonElement] = { record(ServerRequest(_, "workspace/semanticTokens/refresh", "")); done(null) }

    @JsonNotification("StateChange")
    def stateChange(p: JsonObject): Unit = record(at => StateChange(at,
      state = states.lift(number(p, "newState").toInt).getOrElse(number(p, "newState").toString),
      success = verdicts.lift(number(p, "success").toInt).getOrElse(number(p, "success").toString),
      uri = string(p, "uri"), filename = string(p, "filename"),
      verificationCompleted = number(p, "verificationCompleted"), progress = number(p, "progress"),
      time = number(p, "time"), error = string(p, "error").getOrElse("")))

    @JsonNotification("VerificationNotStarted")
    def verificationNotStarted(p: JsonObject): Unit = record(NotStarted(_, string(p, "uri").getOrElse("")))

    @JsonNotification("UnhandledViperServerMessageType")
    def unhandledMessage(p: JsonObject): Unit = record(Unhandled(_, string(p, "msgType").getOrElse(""), string(p, "msg").getOrElse("")))

    @JsonNotification("Log")
    def log(p: JsonObject): Unit = if (p != null) received.synchronized { logLines += 1 }

    @JsonNotification("Hint")
    def hint(p: JsonObject): Unit = record(Other(_, "Hint", p.toString))

    @JsonRequest("GetViperFileEndings")
    def fileEndings(): CompletableFuture[JsonObject] = {
      record(ServerRequest(_, "GetViperFileEndings", ""))
      val endings = new com.google.gson.JsonArray()
      Seq(".vpr", ".sil").foreach(e => endings.add(e))
      val answer = new JsonObject()
      answer.add("fileEndings", endings)
      done(answer)
    }

    // the IDE pins the named files to the root, and answers with nothing
    @JsonRequest("SetupProject")
    def setupProject(p: JsonObject): CompletableFuture[JsonElement] = {
      val others = Option(p.get("otherUris")).filter(_.isJsonArray).map(_.getAsJsonArray.asScala.toSeq.map(_.getAsString)).getOrElse(Seq.empty)
      record(SetupProject(_, string(p, "projectUri").getOrElse(""), others))
      done(null)
    }

    @JsonRequest("GetIdentifier")
    def identifier(p: JsonObject): CompletableFuture[JsonElement] = { record(ServerRequest(_, "GetIdentifier", p.toString)); done(null) }

    @JsonRequest("GetRange")
    def range(p: JsonObject): CompletableFuture[JsonElement] = { record(ServerRequest(_, "GetRange", p.toString)); done(null) }
  }

  private val threads = Executors.newCachedThreadPool(runnable => {
    val thread = new Thread(runnable, "lsp-test-client")
    thread.setDaemon(true)
    thread
  })

  private val launcher = new Launcher.Builder[ViperLanguageServer]()
    .setLocalService(ide)
    .setRemoteInterface(classOf[ViperLanguageServer])
    .setInput(socket.getInputStream)
    .setOutput(socket.getOutputStream)
    .setExecutorService(threads)
    .create()

  val server: ViperLanguageServer = launcher.getRemoteProxy
  private val listening = launcher.startListening()

  /** true once the server has closed the connection */
  def connectionEnded: Boolean = listening.isDone

  // ---------------------------------------------------------------------------------------------
  // what the server has sent

  /** the number of messages received so far: a point in time to wait from, and the place of the next message */
  def mark: Int = received.synchronized(received.size)

  def events(from: Int = 0): Seq[Received] = received.synchronized(received.drop(from).toList)

  def logCount: Int = received.synchronized(logLines)

  /** The first message since `from` that `pick` is defined for, and its place; waits for it. */
  private def find[T](what: String, from: Int, timeoutMs: Long)(pick: PartialFunction[Received, T]): (Int, T) = {
    val deadline = System.currentTimeMillis() + timeoutMs
    var next = from
    received.synchronized {
      while (true) {
        while (next < received.size) {
          if (pick.isDefinedAt(received(next))) return (next, pick(received(next)))
          next += 1
        }
        val remaining = deadline - System.currentTimeMillis()
        if (remaining <= 0) {
          throw new AssertionError(s"within $timeoutMs ms the server did not send: $what. It sent:\n${describe(from)}")
        }
        received.wait(remaining)
      }
      throw new IllegalStateException("unreachable")
    }
  }

  /** The first message since `from` that `pick` is defined for; waits for it. */
  def await[T](what: String, from: Int, timeoutMs: Long = 60000)(pick: PartialFunction[Received, T]): T =
    find(what, from, timeoutMs)(pick)._2

  /** The place of the first message since `from` that `pick` is defined for, counted as `mark`
    * counts; waits for it. Of two messages, the one with the smaller place arrived first.
    */
  def placeOf(what: String, from: Int, timeoutMs: Long = 60000)(pick: PartialFunction[Received, Any]): Int =
    find(what, from, timeoutMs)(pick)._1

  /** The place of the answer to `request` among what the server has sent; waits for it. */
  def placeOfAnswer(request: Pending[_], timeoutMs: Long = 60000): Int =
    find(s"the answer to the request for ${request.what}", 0, timeoutMs) { case a: Answer if a.id == request.id => a }._1

  /** Waits until the server has sent nothing for `quietMs`. */
  def awaitQuiet(quietMs: Long = 500, timeoutMs: Long = 60000): Unit = {
    val deadline = System.currentTimeMillis() + timeoutMs
    var seen = (mark, logCount)
    var since = System.currentTimeMillis()
    while (System.currentTimeMillis() - since < quietMs) {
      if (System.currentTimeMillis() > deadline) throw new AssertionError(s"the server kept sending for $timeoutMs ms")
      Thread.sleep(20)
      val now = (mark, logCount)
      if (now != seen) {
        seen = now
        since = System.currentTimeMillis()
      }
    }
  }

  /** the messages since `from`, one per line, for a failure message */
  def describe(from: Int = 0): String = events(from).map(e => f"  ${e.at / 1000.0}%8.3f $e").mkString("\n")

  // ---------------------------------------------------------------------------------------------
  // what an IDE does

  def initialize(): Unit = {
    val params = new InitializeParams()
    params.setCapabilities(new ClientCapabilities())
    server.initialize(params).get(60, TimeUnit.SECONDS)
    server.initialized(new InitializedParams())
  }

  /** Returns when the server has read everything that was sent before: it reads one message
    * after the other, and this is a request that it answers as it reads it.
    */
  def sync(timeoutMs: Long = 60000): Unit = {
    val request = new JsonObject()
    request.addProperty("clientVersion", "5.0.0")
    server.getVersion(request).get(timeoutMs, TimeUnit.MILLISECONDS)
  }

  /** the text that the editor has of an open file */
  def text(file: Path): String = texts(uriOf(file))

  /** the range of the whole text of an open file */
  private def whole(uri: String): Range = {
    val lines = texts(uri).split("\n", -1)
    new Range(new Position(0, 0), new Position(lines.length - 1, lines.last.length))
  }

  def open(file: Path, text: String): Unit = {
    val uri = uriOf(file)
    texts(uri) = text
    versions(uri) = 1
    server.getTextDocumentService.didOpen(new DidOpenTextDocumentParams(new TextDocumentItem(uri, "viper", 1, text)))
  }

  /** replaces the whole text of an open file, as one edit */
  def edit(file: Path, newText: String): Unit = {
    val uri = uriOf(file)
    val range = whole(uri)
    texts(uri) = newText
    versions(uri) += 1
    server.getTextDocumentService.didChange(new DidChangeTextDocumentParams(
      new VersionedTextDocumentIdentifier(uri, versions(uri)),
      java.util.List.of(new TextDocumentContentChangeEvent(range, newText))))
  }

  /** Replaces a part of the text of an open file, as one edit: from `start` up to `end`, each a
    * line and a character in it, both counted from 0. The rest of the text is not part of the
    * edit, so what the server knows about it can move with the edit.
    */
  def change(file: Path, start: (Int, Int), end: (Int, Int), newText: String): Unit = {
    val uri = uriOf(file)
    val old = texts(uri)
    def offset(position: (Int, Int)): Int = old.split("\n", -1).take(position._1).map(_.length + 1).sum + position._2
    texts(uri) = old.substring(0, offset(start)) + newText + old.substring(offset(end))
    versions(uri) += 1
    server.getTextDocumentService.didChange(new DidChangeTextDocumentParams(
      new VersionedTextDocumentIdentifier(uri, versions(uri)),
      java.util.List.of(new TextDocumentContentChangeEvent(
        new Range(new Position(start._1, start._2), new Position(end._1, end._2)), newText))))
  }

  /** types `newText` into an open file at a line and a character in it, both counted from 0 */
  def insert(file: Path, line: Int, character: Int, newText: String): Unit =
    change(file, (line, character), (line, character), newText)

  /** types `newText` at the end of an open file */
  def append(file: Path, newText: String): Unit = {
    val end = whole(uriOf(file)).getEnd
    insert(file, end.getLine, end.getCharacter, newText)
  }

  def close(file: Path): Unit = {
    val uri = uriOf(file)
    texts -= uri
    server.getTextDocumentService.didClose(new DidCloseTextDocumentParams(new TextDocumentIdentifier(uri)))
  }

  /** `Verify` as the IDE sends it: with the file's current text, unless a test gives it another one */
  def verify(file: Path, backend: String = "silicon", customArgs: String = "--disableCaching", text: Option[String] = None): Unit = {
    val uri = uriOf(file)
    val params = new JsonObject()
    params.addProperty("uri", uri)
    params.addProperty("content", text.orElse(texts.get(uri)).getOrElse(""))
    params.addProperty("manuallyTriggered", true)
    params.addProperty("workspace", "")
    params.addProperty("backend", backend)
    params.addProperty("customArgs", customArgs)
    server.verify(params)
  }

  // ---------------------------------------------------------------------------------------------
  // requests: each is sent without waiting for its answer

  /** Sends a request and returns at once. When the answer arrives it is noted among what the
    * server has sent, as an [[Answer]], so that a test can tell what came before it and what
    * after it. `read` makes of the answer what a test looks at.
    */
  private def ask[A, T](what: String)(send: => CompletableFuture[A])(read: A => T): Pending[T] = {
    val id = received.synchronized { requests += 1; requests }
    val answer = send.thenApply[T]((a: A) => read(a))
      .whenComplete((_: T, error: Throwable) => record(at => Answer(at, id, what, error == null)))
    new Pending(id, what, answer)
  }

  private def document(file: Path): TextDocumentIdentifier = new TextDocumentIdentifier(uriOf(file))

  private def list[A](answer: java.util.List[_ <: A]): Seq[A] = if (answer == null) Seq.empty else answer.asScala.toSeq

  /** the names of the symbols the server lists for `file`, nested ones included */
  def symbolsRequest(file: Path): Pending[Seq[String]] = {
    def names(symbol: DocumentSymbol): Seq[String] =
      symbol.getName +: Option(symbol.getChildren).map(_.asScala.toSeq.flatMap(names)).getOrElse(Seq.empty)
    ask(s"the outline of ${file.getFileName}")(server.getTextDocumentService.documentSymbol(new DocumentSymbolParams(document(file)))) { answer =>
      Option(answer).map(_.asScala.toSeq).getOrElse(Seq.empty).flatMap { symbol =>
        if (symbol.isLeft) Seq(symbol.getLeft.getName) else names(symbol.getRight)
      }
    }
  }

  /** where the server says the name at this position is defined: the file's URI and the line, both counted from 0 */
  def definitionRequest(file: Path, line: Int, character: Int): Pending[Seq[(String, Int)]] =
    ask(s"the definition at $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.definition(new DefinitionParams(document(file), new Position(line, character)))) { answer =>
      if (answer == null) Seq.empty[(String, Int)]
      else if (answer.isLeft) answer.getLeft.asScala.toSeq.map(l => (l.getUri, l.getRange.getStart.getLine))
      else answer.getRight.asScala.toSeq.map(l => (l.getTargetUri, l.getTargetSelectionRange.getStart.getLine))
    }

  /** what the server shows for the name at this position, if anything */
  def hoverRequest(file: Path, line: Int, character: Int): Pending[Option[String]] =
    ask(s"the hover at $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.hover(new HoverParams(document(file), new Position(line, character)))) { answer =>
      Option(answer).map(hover => String.valueOf(hover.getContents.get))
    }

  /** the lines of `file` on which the server highlights the name at this position */
  def highlightsRequest(file: Path, line: Int, character: Int): Pending[Seq[Int]] =
    ask(s"the highlights for $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.documentHighlight(new DocumentHighlightParams(document(file), new Position(line, character)))) { answer =>
      list[DocumentHighlight](answer).map(_.getRange.getStart.getLine)
    }

  /** where the server says the name at this position is used, its declaration included: the file's URI and the line */
  def referencesRequest(file: Path, line: Int, character: Int): Pending[Seq[(String, Int)]] =
    ask(s"the references to $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.references(new ReferenceParams(document(file), new Position(line, character), new ReferenceContext(true)))) { answer =>
      list[Location](answer).map(l => (l.getUri, l.getRange.getStart.getLine))
    }

  /** the numbers that encode the highlighting of `file`, five for each token */
  def semanticTokensRequest(file: Path): Pending[Seq[Int]] =
    ask(s"the highlighting of ${file.getFileName}")(
      server.getTextDocumentService.semanticTokensFull(new SemanticTokensParams(document(file)))) { answer =>
      if (answer == null || answer.getData == null) Seq.empty[Int] else answer.getData.asScala.toSeq.map(_.intValue)
    }

  /** the labels of the inlay hints of the whole of `file` */
  def inlayHintsRequest(file: Path): Pending[Seq[String]] =
    ask(s"the inlay hints of ${file.getFileName}")(
      server.getTextDocumentService.inlayHint(new InlayHintParams(document(file), whole(uriOf(file))))) { answer =>
      list[InlayHint](answer).map { hint =>
        if (hint.getLabel.isLeft) hint.getLabel.getLeft else hint.getLabel.getRight.asScala.toSeq.map(_.getValue).mkString
      }
    }

  /** how many code lenses the server has for `file` */
  def codeLensRequest(file: Path): Pending[Int] =
    ask(s"the code lenses of ${file.getFileName}")(
      server.getTextDocumentService.codeLens(new CodeLensParams(document(file)))) { answer =>
      list[CodeLens](answer).size
    }

  /** the first and the last line of each part of `file` that can be folded */
  def foldingRequest(file: Path): Pending[Seq[(Int, Int)]] =
    ask(s"the folding ranges of ${file.getFileName}")(
      server.getTextDocumentService.foldingRange(new FoldingRangeRequestParams(document(file)))) { answer =>
      list[FoldingRange](answer).map(range => (range.getStartLine, range.getEndLine))
    }

  /** the targets of the links in `file` */
  def linksRequest(file: Path): Pending[Seq[String]] =
    ask(s"the links of ${file.getFileName}")(
      server.getTextDocumentService.documentLink(new DocumentLinkParams(document(file)))) { answer =>
      list[DocumentLink](answer).map(link => String.valueOf(link.getTarget))
    }

  /** whether the server says that there is a name at this position that can be renamed */
  def prepareRenameRequest(file: Path, line: Int, character: Int): Pending[Boolean] =
    ask(s"the name to rename at $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.prepareRename(new PrepareRenameParams(document(file), new Position(line, character)))) { answer =>
      answer != null
    }

  /** how many edits in which file the server makes to rename the name at this position, by the file's URI */
  def renameRequest(file: Path, line: Int, character: Int, newName: String): Pending[Map[String, Int]] =
    ask(s"the renaming of $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.rename(new RenameParams(document(file), new Position(line, character), newName))) { answer =>
      if (answer == null || answer.getChanges == null) Map.empty[String, Int]
      else answer.getChanges.asScala.toSeq.map(change => (change._1, change._2.size)).toMap
    }

  /** the labels of what the server proposes at this position */
  def completionRequest(file: Path, line: Int, character: Int): Pending[Seq[String]] =
    ask(s"the completion at $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.completion(
        new CompletionParams(document(file), new Position(line, character), new CompletionContext(CompletionTriggerKind.Invoked)))) { answer =>
      if (answer == null) Seq.empty[String]
      else if (answer.isLeft) answer.getLeft.asScala.toSeq.map(_.getLabel)
      else answer.getRight.getItems.asScala.toSeq.map(_.getLabel)
    }

  /** the signatures the server shows for the call at this position */
  def signatureHelpRequest(file: Path, line: Int, character: Int): Pending[Seq[String]] =
    ask(s"the signature help at $line:$character of ${file.getFileName}")(
      server.getTextDocumentService.signatureHelp(new SignatureHelpParams(document(file), new Position(line, character)))) { answer =>
      if (answer == null || answer.getSignatures == null) Seq.empty[String] else answer.getSignatures.asScala.toSeq.map(_.getLabel)
    }

  /** how many code actions the server offers for the start of this line; None if it answers with no list */
  def codeActionRequest(file: Path, line: Int): Pending[Option[Int]] =
    ask(s"the code actions for line $line of ${file.getFileName}")(
      server.getTextDocumentService.codeAction(new CodeActionParams(
        document(file), new Range(new Position(line, 0), new Position(line, 0)), new CodeActionContext(new java.util.ArrayList[Diagnostic]())))) { answer =>
      Option(answer).map(_.size)
    }

  /** Format Document: the edits that the server wants made to the text of `file`; see [[LspClient.applied]] */
  def formatRequest(file: Path): Pending[Seq[TextEdit]] =
    ask(s"the formatting of ${file.getFileName}")(
      server.getTextDocumentService.formatting(new DocumentFormattingParams(document(file), new FormattingOptions(2, true)))) { answer =>
      list[TextEdit](answer)
    }

  /** `StopVerification`: the `success` of the server's answer */
  def stopRequest(file: Path): Pending[Boolean] = {
    val request = new JsonObject()
    request.addProperty("uri", uriOf(file))
    ask(s"the stop of ${file.getFileName}")(server.stopVerification(request))(answer => answer.get("success").getAsBoolean)
  }

  // ---------------------------------------------------------------------------------------------
  // requests whose answer is waited for

  /** the names of the symbols the server lists for `file`, nested ones included */
  def symbolNames(file: Path, timeoutMs: Long = 30000): Seq[String] = symbolsRequest(file).get(timeoutMs)

  /** where the server says the name at this position is defined: the file's URI and the line, both counted from 0 */
  def definitionsAt(file: Path, line: Int, character: Int, timeoutMs: Long = 30000): Seq[(String, Int)] =
    definitionRequest(file, line, character).get(timeoutMs)

  /** `StopVerification`; None if the server does not answer in time */
  def stop(file: Path, timeoutMs: Long = 30000): Option[Boolean] = stopRequest(file).within(timeoutMs)

  /** closes the connection without a word, as an IDE that crashes */
  override def close(): Unit = {
    socket.close()
    threads.shutdownNow()
  }
}

object LspClient {

  /** the names of the numbers in a `StateChange` */
  val states: Vector[String] = Vector("Stopped", "Starting", "VerificationRunning", "VerificationPrintingHelp",
    "VerificationReporting", "PostProcessing", "Ready", "Stopping", "Stage", "ConstructingAst")
  val verdicts: Vector[String] = Vector("NA", "Success", "ParsingFailed", "TypecheckingFailed", "VerificationFailed",
    "Aborted", "Error", "Timeout")

  def uriOf(file: Path): String = file.toUri.toString

  /** `text` after the edits of an answer were made to it, as an editor makes them: each replaces
    * a range of the text as it was, and a position behind the end of a line or of the text means
    * that end.
    */
  def applied(text: String, edits: Seq[TextEdit]): String = {
    // where each line starts; one entry more than there are lines
    val starts = text.split("\n", -1).scanLeft(0)(_ + _.length + 1)
    def offset(position: Position): Int =
      if (position.getLine >= starts.length - 1) text.length
      else math.min(starts(position.getLine).toLong + position.getCharacter, starts(position.getLine + 1) - 1L).toInt
    edits.sortBy(edit => -offset(edit.getRange.getStart)).foldLeft(text) { (result, edit) =>
      result.substring(0, offset(edit.getRange.getStart)) + edit.getNewText + result.substring(offset(edit.getRange.getEnd))
    }
  }

  /** A request to the server that it may not have answered yet: `what` says in words what was
    * asked for. Its answer is found among what the server has sent by `id`.
    */
  final class Pending[T](val id: Int, val what: String, answer: CompletableFuture[T]) {

    /** whether the server has answered, be it with an error */
    def isAnswered: Boolean = answer.isDone

    /** waits for the answer, be it an error; false if there is none in time */
    def awaitAnswer(timeoutMs: Long): Boolean =
      try {
        answer.get(timeoutMs, TimeUnit.MILLISECONDS)
        true
      } catch {
        case _: TimeoutException => false
        case _: java.util.concurrent.ExecutionException => true
      }

    /** the answer; None if the server does not answer in time */
    def within(timeoutMs: Long): Option[T] =
      try Some(answer.get(timeoutMs, TimeUnit.MILLISECONDS)) catch { case _: TimeoutException => None }

    /** the answer; fails if the server does not answer in time */
    def get(timeoutMs: Long = 30000): T =
      within(timeoutMs).getOrElse(throw new AssertionError(s"within $timeoutMs ms the server did not answer the request for $what"))
  }

  /** something the server sent, with the time since the client connected, in milliseconds */
  sealed trait Received { def at: Long }

  final case class StateChange(at: Long, state: String, success: String, uri: Option[String], filename: Option[String],
                               verificationCompleted: Double, progress: Double, time: Double, error: String) extends Received {
    /** the notification that ends a `Verify` with a verdict */
    def isResult: Boolean = state == "Ready" && verificationCompleted == 1.0
    override def toString: String = s"StateChange($state" + (if (success != "NA") s", $success" else "") +
      uri.map(u => s", uri=${u.split('/').last}").getOrElse("") + filename.map(f => s", filename=$f").getOrElse("") +
      (if (verificationCompleted >= 0) s", verificationCompleted=$verificationCompleted" else "") +
      (if (progress >= 0) s", progress=$progress" else "") + ")"
  }

  final case class Diagnostics(at: Long, uri: String, items: Seq[Diagnostic]) extends Received {
    def messages: Seq[String] = items.map(_.getMessage)
    override def toString: String = s"Diagnostics(${uri.split('/').last}, ${items.size}: ${messages.map(_.take(70)).mkString(" | ")})"
  }

  final case class NotStarted(at: Long, uri: String) extends Received

  final case class Unhandled(at: Long, msgType: String, msg: String) extends Received {
    override def toString: String = s"Unhandled($msgType)"
  }

  /** the server's request `SetupProject`: the files that it pins to the root `root`, all by their URIs */
  final case class SetupProject(at: Long, root: String, others: Seq[String]) extends Received {
    override def toString: String = s"SetupProject(${root.split('/').last}: ${others.map(_.split('/').last).mkString(", ")})"
  }

  final case class ServerRequest(at: Long, method: String, params: String) extends Received

  /** the server's answer to the request of a test that [[Pending]] `id` stands for; `ok` is false for an error */
  final case class Answer(at: Long, id: Int, what: String, ok: Boolean) extends Received {
    override def toString: String = s"Answer($what" + (if (ok) "" else ", an error") + ")"
  }

  final case class Other(at: Long, method: String, params: String) extends Received
}

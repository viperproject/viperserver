// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2022 ETH Zurich.

package viper.server.frontends.lsp

import ch.qos.logback.classic.Logger
import org.eclipse.lsp4j.Range
import viper.server.core.VerificationExecutionContext

import scala.concurrent.Future
import scala.jdk.CollectionConverters._
import scala.jdk.FutureConverters._
import org.eclipse.lsp4j.{Position, TextEdit}
import viper.server.core.ViperBackendConfig
import viper.server.frontends.lsp.file.{FileManager, FormatRequest, ParseTurn, RootParse, Run, RunState, Snapshot, TextVersion}
import viper.server.utility.Helpers.validateViperFile
import java.nio.file.Path
import java.util.concurrent.CompletableFuture
import scala.util.control.NonFatal

/** Manages per-client state and interacts with the server instance (which is shared among all clients).
 *  It owns one `FileManager` per open file, the two main components of a file
 *  manager are: `ProjectManager` and `ParseResults`. Each `FileManager`
 *  also contains a `LeafManager` which holds and manages all lsp state for the
 *  given file. For a directory with `a.vpr`, `b.vpr`, `c.vpr` and `d.vpr`,
 *  where `a.vpr` imports `b.vpr` and `c.vpr` while `d.vpr` imports `c.vpr` and
 *  with an IDE that has all of these files open, the structure is as follows:
 *
 *  1x `ClientCoordinator` owns:
 *  - 4x `FileManager`
 * 
 *  The `FileManager` for `a.vpr` owns:
 *  - 1x `LeafManager` for `a.vpr`
 *  - 2x `LeafManager` (clones) for `b.vpr` and `c.vpr`
 * 
 *  The `FileManager` for `b.vpr` owns:
 *  - 1x `LeafManager` for `b.vpr` (disabled)
 * 
 *  The `FileManager` for `c.vpr` owns:
 *  - 1x `LeafManager` for `c.vpr` (disabled)
 * 
 *  The `FileManager` for `d.vpr` owns:
 *  - 1x `LeafManager` for `d.vpr`
 *  - 1x `LeafManager` (clone) for `c.vpr`
 * 
 *  In this structure there are two "projects" (`a.vpr` and `d.vpr`) and two
 *  leaves (`b.vpr` and `c.vpr`) that have their local `LeafManager` disabled.
 * 
 *  If the IDE closes `a.vpr`, the `FileManager` and all 3 `LeafManager`s it
 *  owns are dropped (any verification state/diagnostics are removed). The
 *  `LeafManager` of `b.vpr` becomes "enabled" and ready to be used, while the
 *  `FileManager` for `c.vpr` remains disabled due to also being a leaf of
 *  `d.vpr`. We duplicate the `LeafManager`s for imported files in each project
 *  as the lsp state might differ for the same file (e.g. if `a.vpr` and `d.vpr`
 *  both define a different `foo` function which `c.vpr` uses -> different go to
 *  definition).
 *
 *  How a file is parsed and verified:
 *   - Every open root gets a parse of its current text without being asked: at its open, and
 *     after a change as soon as no parse runs. Parses run one at a time, because Silver keeps
 *     some of their errors in one list for the JVM.
 *   - A root keeps the record of its last parse. Feature requests are answered from it, and wait
 *     until it is of the current text.
 *   - A run is a `Verify` that has not been answered, and there is one at a time. It parses the
 *     texts as they are when its `Verify` arrives, its parse comes before any other, and it is
 *     always answered: with `Ready` or with `VerificationNotStarted`.
 *   - A stop ends the run. If its verification is running, the `Ready` follows when that has
 *     ended, and no other run begins before.
 *
 *  Everything this class and its files hold is read and written under `lock`. The long work is
 *  done outside it: a parse, a verification, and working out what the features need.
 */
class ClientCoordinator(val server: ViperServerService)(implicit executor: VerificationExecutionContext) {
  val localLogger: Logger = ClientLogger(this, "Client logger", server.config.logLevel()).get
  val logger: Logger = server.combineLoggers(Some(localLogger))
  private var _client: Option[IdeLanguageClient] = None
  /** Each file is managed individually. Handling one file can add or remove another, so whoever
    * goes through the files does so on a copy (`files`).
    */
  private val _files: scala.collection.mutable.Map[String, FileManager] = scala.collection.mutable.LinkedHashMap()
  private def files: Seq[FileManager] = _files.values.toSeq
  private def getFile(uri: String): Option[FileManager] = _files.get(uri)
  private var _vprFileEndings: Option[Array[String]] = None

  /** the one lock of this client's state */
  private[lsp] val lock: Object = new Object

  /** what holds the parse flag */
  private var parseHolder: Option[ParseTurn] = None
  /** what gets the parse flag when its holder is over: the parse of the run, or one Format Document */
  private var parseNext: Option[ParseTurn] = None
  /** the last run; there is one at a time */
  private var run: Option[Run] = None
  /** every parse uses the parser options of the last `Verify`, and none before the first */
  private def parserOptions: ViperBackendConfig = run.map(_.backend).getOrElse(ViperBackendConfig("silicon", ""))
  /** the run, as long as it has not been answered */
  private def outstandingRun: Option[Run] = run.filter(_.outstanding)

  /** for what reads or writes the state of this client: the caller has to hold `lock` */
  private def locked(): Unit = assert(Thread.holdsLock(lock), "the lock of the client's state is not held")

  def client: Option[IdeLanguageClient] = {
    _client
  }

  def setClient(c: IdeLanguageClient): Unit = {
    assert(_client.isEmpty, "setting client failed - client has already been set")
    _client = Some(c)
  }

  /** called when client disconnects; the server should however remain running */
  def exit(): Unit = lock.synchronized {
    stopAllRunningVerifications()
    _client = None
  }

  /** whether `fm` is still the manager of its file: a file that was closed is no longer managed */
  def manages(fm: FileManager): Boolean = { locked(); getFile(fm.file_uri).exists(_ eq fm) }
  def isRoot(uri: String): Boolean = { locked(); getFile(uri).exists(_.isRoot) }
  /** whether the run that is outstanding is of `fm` */
  def hasRun(fm: FileManager): Boolean = { locked(); outstandingRun.exists(_.file eq fm) }
  /** For a file that is a root, only its own manager publishes diagnostics, and not the manager
    * that a root that imports it has for it.
    */
  def publishes(m: file.Manager): Boolean = { locked(); getFile(m.file.file_uri).filter(_.isRoot).forall(_.root eq m) }
  def announceProject(root: String): Unit = { locked(); getFile(root).filter(_.isRoot).foreach(_.announceProject()) }

  ///////////////////////
  // Changes
  ///////////////////////

  /** the open roots that read the file `uri` as an import */
  private def rootsReading(uri: String): Seq[FileManager] =
    files.filter(_.projectLeaves.exists(_.contains(uri)))

  def openFile(uri: String, version: Int, text: String): Unit = lock.synchronized {
    val fm = getFileManager(uri, Some(text))
    // another text than that of an earlier open, whatever its version
    fm.text = Some(TextVersion(new Object, version))
    for (root <- rootsReading(uri); leaf <- root.getInProjectOpt(uri)) leaf.content.set(text)
    checkParses()
  }

  /** Applies the edits of one change to the server's text of the file, and to what is stored for
    * it. An edit that cannot be applied is not handled: one whose range is not in the server's
    * text, or one without a range, which gives the whole new text and which VS Code does not send
    * to a server that asks for ranges. The call throws, and from then on the server's text can
    * differ from the editor's; nothing notices or repairs that. It has not been seen. LSP has no
    * request for the text of a document; a close and an open of the file give the server the
    * whole text again.
    */
  def handleChange(uri: String, version: Int, edits: Seq[(Range, String)]): Unit = lock.synchronized {
    val fm = getFileManager(uri)
    for ((range, text) <- edits) {
      fm.handleContentChange(range, text)
      rootsReading(uri).foreach(_.handleChangeInLeaf(uri, range, text))
    }
    fm.text = fm.text.map(_.copy(version = version))
    checkParses()
  }

  def closeFile(uri: String): Unit = lock.synchronized {
    getFile(uri).foreach(fm => {
      // the roots that read it read it from disk again
      fm.text = None
      // the run of a file that is closed is stopped
      outstandingRun.filter(_.file eq fm).foreach(endRun)
      fm.removeDiagnostics()
      if (fm.isRoot) {
        logger.trace(s"Removing FileManager for $uri")
        _files.remove(uri).foreach(_.close())
      }
      checkParses()
    })
  }

  def resetDiagnostics(uri: Option[String]): Unit = lock.synchronized {
    uri match {
      case Some(uri) => getFileManager(uri).removeDiagnostics()
      case None => files.foreach(_.removeDiagnostics())
    }
  }

  /** the versions of the texts of the open files, as they are now */
  private def versions: Map[Path, TextVersion] =
    files.flatMap(fm => fm.text.map(Snapshot.key(fm.path) -> _)).toMap

  /** Whether the record of `root` is of the current text: the root and every file of its project
    * is open at the version that the last parse read, or was read from disk and is not open.
    */
  def isCurrent(root: FileManager): Boolean = {
    locked()
    val now = versions
    root.projectManagers.exists(_.forall(m => m.parsed == now.get(Snapshot.key(m.file.path))))
  }

  /** Asks the IDE to fetch highlighting, inlay hints and code lenses again: it does so by itself
    * only for a file that was edited.
    */
  def refresh(): Unit = client.foreach(c => {
    c.refreshCodeLenses()
    c.refreshInlayHints()
    c.refreshSemanticTokens()
  })

  ///////////////////////
  // The parse flag
  ///////////////////////

  /** the texts of the open files with their versions, as they are now */
  private def snapshot(): Snapshot =
    new Snapshot(files.flatMap(fm => fm.text.map(v => Snapshot.key(fm.path) -> ((v, fm.content.fileContent.mkString("\n"))))).toMap)

  /** Starts `parse` and gives it the parse flag, which has to be free. A parse that cannot be
    * started goes through the steps of one that threw, and is over when this returns.
    */
  private def startRootParse(parse: RootParse): Unit = {
    val root = parse.root
    // the flag is taken before the job is submitted: its listener may be called at once, on another thread
    parseHolder = Some(parse)
    val started = try {
      if (!validateViperFile(root.path.toString)) Left("the file is not on disk, or it cannot be written")
      else server.requestAst(root.path.toString, parse.backend, parse, Some(localLogger), Some(parse.texts)).toRight("the server is busy")
    } catch {
      case NonFatal(e) => Left(e.toString)
    }
    started match {
      case Right(job) =>
        parse.job = Some(job)
        sendStateChangeNotification(StateChangeParams(VerificationState.ConstructingAst.id, filename = root.filename))
      case Left(why) => parse.couldNotStart(why)
    }
  }

  /** The parse that holds the flag is over: its root's record is replaced, or it has ended after
    * a cancel, or it was the parse of a Format Document. What waits for the flag gets it; if
    * nothing does, a root that needs a parse gets one.
    */
  def parseOver(): Unit = {
    locked()
    parseHolder = None
    val next = parseNext
    parseNext = None
    next match {
      case Some(p: RootParse) => startRootParse(p)
      case Some(f: FormatRequest) => startFormat(f)
      case None => checkParses()
    }
  }

  /** Asks the parse that holds the flag to cancel, if it is the parse of a root. Whether it ends
    * as cancelled is the engine's verdict: a parse that had returned is used like any other. A
    * Format Document's parse cannot be cancelled.
    */
  private def cancelParse(): Unit = parseHolder match {
    case Some(p: RootParse) => p.job.foreach(_.cancel())
    case _ =>
  }

  /** What waits for the parse flag no longer does. A Format Document is answered without edits. */
  private def leaveParseNext(): Unit = {
    parseNext.foreach { case f: FormatRequest => f.reject(); case _: RootParse => }
    parseNext = None
  }

  /** Every open root gets a parse of its current text: if no parse is running and nobody waits to
    * start one, a parse is started for a root whose record is not of its current text.
    *
    * A root whose record is of its current text has no waiting requests. The record can become
    * current without a parse, when a file that it read from disk was opened and is closed again.
    */
  private def checkParses(): Unit = {
    files.filterNot(_.needsParse).foreach(_.answerAllWaiting())
    if (parseHolder.isEmpty && parseNext.isEmpty)
      files.find(_.needsParse).foreach(root => startRootParse(new RootParse(root, snapshot(), parserOptions, None)))
  }

  ///////////////////////
  // The run
  ///////////////////////

  /** Handles a `Verify`. It begins a run, unless it is answered `VerificationNotStarted` here. */
  def verify(data: VerifyParams): Unit = lock.synchronized {
    def notStarted(why: String): Unit = {
      logger.info(s"The verification cannot be started: $why")
      client.map{_.notifyVerificationNotStarted(VerificationNotStartedParams(data.uri))}
    }
    val fm = getFile(data.uri).filter(_.isOpen)
    if (!server.isRunning) {
      if (data.manuallyTriggered) hint("The server is not ready yet")
      notStarted("the server is not running")
    } else if (outstandingRun.nonEmpty) notStarted("a run is outstanding and has to be stopped first")
    else if (fm.isEmpty) notStarted("the file is not open")
    else if (!validateViperFile(fm.get.path.toString)) notStarted("the file is not on disk, or it cannot be written")
    else {
      val root = fm.get
      val backend = ViperBackendConfig(data.backend, data.customArgs)
      logger.info(s"verify ${root.filename} (${data.backend} ${data.customArgs})")
      // a file that an open root imports becomes a root
      root.becomeRoot()
      val r = new Run(root, backend, data.manuallyTriggered)
      run = Some(r)
      // what the last run has reported goes
      root.replaceDiagnostics(false, Seq())
      // The run parses its input, which is the texts as they are now. Its parse comes before any
      // other: a Format Document that waits gives way, and a parse that is running is asked to cancel.
      val parse = new RootParse(root, snapshot(), backend, Some(r))
      leaveParseNext()
      if (parseHolder.isEmpty) startRootParse(parse)
      else {
        cancelParse()
        parseNext = Some(parse)
      }
    }
  }

  /** Ends the run `r`: at once if it only waits, and when its verification has ended otherwise.
    * False if it is already being stopped.
    */
  private def endRun(r: Run): Boolean = r.state match {
    case RunState.Waiting =>
      leaveItsParse()
      r.notCompleted()
      true
    case RunState.Verifying =>
      r.stopVerification()
      true
    case _ => false
  }

  /** The run that waits is about to be over: its parse does not start if it has not. If it runs,
    * it goes on as the parse of a root. Only the parse of the run waits for the flag as a parse.
    */
  private def leaveItsParse(): Unit = parseNext match {
    case Some(_: RootParse) => parseNext = None
    case _ =>
  }

  /** Handles a stop. The request's answer is this method's result; a `Ready` goes out before it if
    * no verification has to end first.
    */
  def stopRunningVerification(uri: String): Boolean = lock.synchronized {
    outstandingRun match {
      case Some(r) => endRun(r)
      case None =>
        // in the IDE's view a run is outstanding, and only a `Ready` ends it there
        sendNotCompleted(uri)
        true
    }
  }

  /** tells the IDE that the run of the file `uri` is over without a verdict */
  def sendNotCompleted(uri: String): Unit =
    sendStateChangeNotification(StateChangeParams(VerificationState.Ready.id, verificationCompleted = 0, verificationNeeded = 0, uri = uri))

  /** Stops the run and the parse without waiting for them, and forgets the files: nothing is
    * parsed afterwards. For a `shutdown` and for the end of the connection.
    */
  def stopAllRunningVerifications(): Unit = lock.synchronized {
    outstandingRun.foreach(endRun)
    leaveParseNext()
    // no parse will come for what waits
    files.foreach(_.answerAllWaiting())
    _files.clear()
    cancelParse()
  }

  ///////////////////////
  // Format Document
  ///////////////////////

  /** Handles a Format Document. Its parse comes before any parse that only keeps a root's record
    * current: such a parse is asked to cancel, and the formatting starts when it is over. If a run
    * waits for a parse, or another Format Document has not been answered, the answer is no edits.
    */
  def reformat(uri: String): CompletableFuture[java.util.List[_ <: TextEdit]] = lock.synchronized {
    val request = new FormatRequest(getFileManager(uri).path)
    if (run.exists(_.state == RunState.Waiting) || parseNext.nonEmpty) request.reject()
    else parseHolder match {
      case None => startFormat(request)
      case Some(_: RootParse) =>
        cancelParse()
        parseNext = Some(request)
      case Some(_: FormatRequest) => request.reject()
    }
    request.answer
  }

  /** Formats the text of the request's file as it is now, on the job pool, where the task of
    * every parse runs. The parse flag has to be free.
    */
  private def startFormat(request: FormatRequest): Unit = {
    val texts = snapshot()
    val path = request.path
    executor.execute(() => {
      var formatted: Option[String] = None
      // the parse flag is released and the request is answered whatever happens
      try {
        logger.info(s"reformatting the file ${path.getFileName}")
        formatted = server.reformatFile(path.toString, Some(localLogger), Some(texts))
      } catch {
        case NonFatal(e) => logger.debug(s"Error reformatting ${path.getFileName}: $e")
      } finally {
        try {
          lock.synchronized(parseOver())
        } finally {
          val edits = formatted.map(text => new TextEdit(new Range(new Position(0, 0), new Position(Int.MaxValue, Int.MaxValue)), text)).toSeq
          request.answer.complete(edits.asJava)
        }
      }
    })
    parseHolder = Some(request)
  }

  /** flushes verification cache, optionally only for a particular file */
  def flushCache(uriOpt: Option[String], backendOpt: Option[String]): Future[Unit] = {
    (uriOpt, backendOpt) match {
      case (Some(uri), Some(backend)) =>
        val success = server.flushCachePartially(Some((backend, uri)), Some(localLogger))
        if (success) {
          Future.unit
        } else {
          Future.failed(new Exception(s"Flushing the cache failed because no cache for backend $backend and file $uri not found"))
        }

      case (Some(_), None) =>
        Future.failed(new Exception(s"Flushing the cache failed because no backend is currently selected"))

      case (None, _) =>
        logger.info("Flushing entire cache...")
        val success = server.flushCachePartially(None, Some(localLogger))
        if (success) {
          Future.unit
        } else {
          Future.failed(new Exception(s"Flushing the cache failed"))
        }
    }
  }

  /** Notifies the client about a state change */
  def sendStateChangeNotification(params: StateChangeParams): Unit = {
    try {
      client.get.notifyStateChanged(params)
    } catch {
      case e: Throwable => logger.debug(s"Error while changing state: $e")
    }
  }

  def refreshEndings(): Future[Array[String]] = {
    client.map{_.requestVprFileEndings().asScala.map(response => {
      _vprFileEndings = Some(response.fileEndings)
      response.fileEndings
    })}.getOrElse(Future(Array()))
  }

  def isViperSourceFile(uri: String): Future[Boolean] = {
    _vprFileEndings
      // if available, take it:
      .map(endings => Future.successful(endings))
      // if file endings are not yet available, get them from the client:
      .getOrElse(refreshEndings())
      // now check that `uri` ends with one of the file endings:
      .map(endings => endings.exists(ending => uri.endsWith(ending)))
  }

  def hint(message: String, showSettingsButton: Boolean = false, showViperToolsUpdateButton: Boolean = false): Unit = {
    client.map{_.notifyHint(HintMessage(message, showSettingsButton, showViperToolsUpdateButton ))}
  }

  private def getFileManager(uri: String, content: Option[String] = None): FileManager = {
    _files.get(uri) match {
      case Some(fm) =>
        // Override the content if we are given one
        content.foreach(fm.content.set)
        fm
      case None =>
        logger.trace(s"FileManager created for $uri")
        val fm = FileManager(uri, this, content)
        _files.put(uri, fm)
        fm
    }
  }
  def getRoot(uri: String): FileManager = {
    locked()
    val fm = getFileManager(uri)
    fm.projectRoot.map(getFileManager(_)).getOrElse(fm)
  }

  ///////////////////////
  // Project management
  ///////////////////////

  def addToOtherProject(uri: String, root: String, getContents: Boolean): Option[String] = {
    locked()
    val fm = getFileManager(uri)
    val becomesLeaf = fm.isRoot && !fm.staysRoot
    // No parse of its own will come for what waits at it, and its record is no longer kept
    // current: when it is a root again, it has not been parsed.
    if (becomesLeaf) {
      fm.answerAllWaiting()
      fm.root.parsed = None
      fm.lastPhase = None
    }
    val content = fm.addToOtherProject(root, getContents)
    // from now on the root that imports it publishes its diagnostics
    if (becomesLeaf) getFile(root).flatMap(_.getInProjectOpt(uri)).foreach(_.publishDiags())
    content
  }
  /** An open file that no root imports any more is a root itself: it has no record, so it gets its parse. */
  def removeFromOtherProject(uri: String, root: String) = {
    locked()
    getFile(uri).filter(_.removeFromOtherProject(root)).foreach(fm => {
      if (!fm.isOpen) {
        logger.trace(s"Removing FileManager for $uri")
        _files.remove(uri).foreach(_.close())
      }
    })
  }
}

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import java.net.URI
import java.nio.file.{Path, Paths}
import viper.server.core.VerificationExecutionContext
import viper.server.frontends.lsp
import viper.silver.ast
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.Try

case class PathInfo(file_uri: String) {
  val uri: URI = URI.create(file_uri)
  val path: Path = Paths.get(uri)
  val filename: String = path.getFileName.toString
}

trait ManagesLeaf {
  /** If this file is a root, this is the relevant lsp data for the file. If
   * this file is a leaf, this `LeafManager` is disabled and the lsp data is
   * handled by a duplicated `LeafManager` owned by the root of the project. */
  val root: LeafManager

  def file: PathInfo = root.file
  def content: lsp.file.FileContent = root.content
  def coordinator: lsp.ClientCoordinator = root.coordinator

  def file_uri: String = file.file_uri
  // The `file_uri` we have from VS Code has the `:` after the windows drive
  // letter encoded as `%3A`. Viper doesn't do this, so hack here to allow for
  // string comparisons.
  def unescape(uri: String): String = uri.replaceFirst("%3A", ":")
  def filename: String = file.filename
  def path: Path = file.path

  /** Evaluates `f` once the record of this root is of the current text; at once if it already
    * is. See [[FileManager.getInFuture]].
    */
  def getInFuture[T](f: => T): Future[T]
}

/** The text of an open file, as the editor names it: its version there, and which open it is of.
  * A file that is closed and opened again has another text, whatever its version: VS Code starts
  * the versions of a file anew when it changed on disk while it was closed.
  */
case class TextVersion(opened: AnyRef, version: Int)

/** One file that the editor has open, or that an open file imports.
  *
  * The record of a root's last parse is with the files of its project: the diagnostics and what
  * the features need in their containers, and the version of each file that the parse read in
  * `LeafManager.parsed`. A root that has not been parsed has read no version of its own text.
  *
  * Everything in it is read and written under the coordinator's lock.
  */
class FileManager(val root: LeafManager)(implicit executor: VerificationExecutionContext)
  extends ProjectManager with ParseResults with QuantifierCodeLens with QuantifierInlayHints with SignatureHelp {

  override val ec: ExecutionContext = executor

  /** the editor's version of the text, if the editor has the file open; a file that is only imported is read from disk */
  var text: Option[TextVersion] = None
  def isOpen: Boolean = text.isDefined
  /** a root gets a parse when its record is not of its current text */
  def needsParse: Boolean = isOpen && isRoot && !coordinator.isCurrent(this)

  /** a file that a `Verify` has made a root stays one while its run is outstanding */
  override def staysRoot: Boolean = coordinator.hasRun(this)

  /** the requests that wait for a record of the current text */
  private val waiting: ArrayBuffer[() => Unit] = ArrayBuffer()

  /** A feature request is answered when the record is of the current text. Only an open root gets
    * parses, so anything else is answered at once from what is there. Called under the lock.
    */
  override def getInFuture[T](f: => T): Future[T] =
    if (!needsParse) Future.fromTry(Try(f))
    else {
      val answer = Promise[T]()
      waiting += (() => { answer.complete(Try(f)); () })
      answer.future
    }

  /** answers every waiting request from what is there */
  def answerAllWaiting(): Unit = {
    val now = waiting.toList
    waiting.clear()
    now.foreach(_())
  }

  def close(): Unit = {
    answerAllWaiting()
    teardownProject()
  }
}

object FileManager {
  def apply(file_uri: String, coordinator: lsp.ClientCoordinator, c: Option[String])(implicit executor: VerificationExecutionContext): FileManager = {
    val file = PathInfo(file_uri)
    // In some cases the IDE doesn't send the content to use, then load it ourselves.
    // Note that the file may have been deleted in the meantime!
    val fileContent = c.getOrElse(ast.utility.DiskLoader.loadContent(file.path).getOrElse(""))
    val content = lsp.file.FileContent(file.path, fileContent)
    new FileManager(LeafManager(file, coordinator, content))
  }
}

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import viper.server.frontends.lsp.{SetupProjectParams, Lsp4jSemanticHighlight}
import scala.collection.Set
import scala.collection.mutable.{ArrayBuffer, Map}
import org.eclipse.lsp4j.Range

import org.eclipse.lsp4j
import viper.silver.ast.utility.lsp
import viper.silver.ast.utility.lsp.SelectionBoundScopeTrait
import scala.annotation.unused
import scala.concurrent.Future

case class LeafInfo(private val roots: ArrayBuffer[String]) {
  def lastRoot: String = roots.last
  def addRoot(root: String) = {
    roots -= root
    roots += root
  }
  def removeRoot(root: String): Boolean = {
    roots -= root
    roots.isEmpty
  }
  def rootsIter: Iterator[String] = roots.iterator
}
object LeafInfo {
  def apply(root: String): LeafInfo = new LeafInfo(ArrayBuffer(root))
}

trait ProjectAware extends ManagesLeaf {
  def getInProjectOpt(uri: String): Option[LeafManager]
  def getInProject(uri: String): LeafManager
  def answersFrom(uri: String): LeafManager
  def getSignatureHelpProject(uri: String, keyword: String, pos: lsp4j.Position, range: Range): Seq[lsp4j.SignatureInformation]
}

/** Manages a Viper project consisting of the root file and all imported files.
 * Note that any Viper file can be either of the two: a root of a project or as
 * a leaf in other project(s). See documentation of `ClientCoordinator`. */
trait ProjectManager extends ProjectAware {
  /** The current project for which this is a root (Left), or the set of project
   * roots for which this file is a leaf (Right). If this is a leaf, this
   * `ProjectManager` will not handle any lsp features: that will instead be
   * done by the `LeafManager` duplicated in the corresponding roots. */
  var project: Either[Map[String, LeafManager], LeafInfo] = Left(Map())
  private def getRootOpt: Option[Map[String, LeafManager]] = project.left.toOption

  def removeFromOtherProject(toRemove: String): Boolean = {
    val becomeRoot = project.map(li => li.removeRoot(toRemove)).getOrElse(false);
    if (becomeRoot) {
      project = Left(Map())
    }
    becomeRoot
  }
  /** whether this root stays a root when the parse of another root imports it */
  def staysRoot: Boolean

  def addToOtherProject(newRoot: String, getContents: Boolean): Option[String] = {
    project match {
      case Left(_) if staysRoot =>
      case Left(_) =>
        teardownProject()
        project = Right(LeafInfo(newRoot))
      case Right(li) =>
        li.addRoot(newRoot)
    }
    if (getContents) Some(root.content.fileContent.mkString("\n")) else None
  }

  /** Makes this file a root. The roots that import it keep their data about it, but the IDE is
    * told at once that it is no longer part of their projects.
    */
  def becomeRoot(): Unit = {
    val oldRoots = project.toOption.map(_.rootsIter.toList).getOrElse(Nil)
    if (oldRoots.nonEmpty) {
      project = Left(Map())
      announceProject()
      oldRoots.foreach(coordinator.announceProject)
    }
  }

  /** tells the IDE the files of this root's project; a file that is a root itself is not among them */
  def announceProject(): Unit = {
    val leaves = getRootOpt.map(_.keySet.toSeq).getOrElse(Seq()).filterNot(coordinator.isRoot)
    coordinator.client.map{_.requestSetupProject(SetupProjectParams(file_uri, leaves.toArray))}
  }

  def addToThisProject(uri: String): LeafManager = {
    val project = getRootOpt.get
    val existing = project.get(uri)
    // We need to call this even if `existing` is defined to set ourselves as
    // the `lastRoot` in the `LeafInfo` of the leaf.
    val file = coordinator.addToOtherProject(uri, file_uri, existing.isEmpty)
    existing.getOrElse({
      coordinator.logger.error("Creating new LeafManager for " + uri)
      val l = LeafManager(uri, file.get, coordinator)
      project.put(uri, l)
      l
    })
  }

  def teardownProject() = {
    removeDiagnostics()
    for (p <- projectLeaves; leaf <- p) {
      coordinator.removeFromOtherProject(leaf, file_uri)
    }
  }
  def setupProject(imports: Set[String]) = {
    val oldProject = getRootOpt.getOrElse(Map())
    val toRemove = oldProject.keySet.diff(imports)
    for (p <- toRemove) {
      oldProject.remove(p)
      coordinator.removeFromOtherProject(p, file_uri)
    }
    project = Left(oldProject)
    for (p <- imports) {
      addToThisProject(p)
    }
    announceProject()
  }

  def projectRoot: Option[String] = project.toOption.map(_.lastRoot)
  def projectLeaves: Option[Set[String]] = getRootOpt.map(_.keySet)
  def projectManagers: Option[Iterator[LeafManager]] = getRootOpt.map(p => Iterator(root) ++ p.valuesIterator)
  def isRoot: Boolean = project.isLeft

  override def getInProjectOpt(uri: String): Option[LeafManager] =
    if (unescape(uri) == unescape(file_uri)) Some(root) else getRootOpt.get.get(uri)
  /** Gets a file in the current project, or adds it if missing. The latter can
   * happen when, e.g. we get errors in imported files before we get the
   * `PProgram` itself (to setup the project).
  */
  override def getInProject(uri: String): LeafManager =
    getInProjectOpt(uri).getOrElse(addToThisProject(uri))
  /** What this project has about the file `uri`, to answer a request from. A request never adds a
    * file to a project: for a file that is not in it, there is no data.
    */
  override def answersFrom(uri: String): LeafManager = inProject(uri).getOrElse(LeafManager(uri, "", coordinator))
  /** the manager of the file `uri` if it is this file or in its project; nothing is added */
  private def inProject(uri: String): Option[LeafManager] =
    if (unescape(uri) == unescape(file_uri)) Some(root) else getRootOpt.flatMap(_.get(uri))

  def removeDiagnostics(): Unit = {
    projectManagers.foreach(_.foreach(_.removeDiagnostics()))
  }

  /** Puts `vs` in place of the diagnostics of the parse (`first`) or of the verification, for
    * every file of the project.
    */
  def replaceDiagnostics(first: Boolean, vs: Seq[Diagnostic]): Unit = {
    val byManager = vs.groupBy(_.file.toUri().toString()).toSeq.map(g => (getInProject(g._1), g._2))
    byManager.foreach(g => g._1.replaceDiagnostics(first, g._2))
    for (ms <- projectManagers; m <- ms if !byManager.exists(_._1 eq m)) m.replaceDiagnostics(first, Seq())
  }
  override def resetContainers(first: Boolean): Unit = {
    projectManagers.foreach(_.foreach(_.resetContainers(first)))
  }

  private def addBtf[V <: lsp.HasRangePositions with lsp.BelongsToFile](toC: String => Seq[V] => Unit, vs: Seq[V]): Unit = {
    val grouped = vs.groupBy(_.file.toUri().toString())
    grouped foreach (g => toC(g._1)(g._2))
  }

  private def addSib[V <: lsp.HasRangePositions with lsp.SelectableInBound](toC: String => Seq[V] => Unit, vs: Seq[V]): Unit = {
    val grouped = vs.groupBy(_.bound match {
      case bound: SelectionBoundScopeTrait => bound.scope.file.toUri().toString()
      case _ => file_uri
    })
    grouped foreach (g => toC(g._1)(g._2))
  }

  def addCodeLens(first: Boolean)(vs: Seq[lsp.CodeLens]): Unit =
    addBtf(uri => getInProject(uri).addCodeLens(first), vs)

  /** Adds diagnostics to those that are there, for the files of the project. Only a parse changes
    * a project: what a verification reports for a file that has left the project meanwhile is
    * not shown.
    */
  override def addDiagnostic(first: Boolean)(vs: Seq[Diagnostic]): Unit =
    addBtf[Diagnostic](uri => ds => inProject(uri).foreach(_.addDiagnostic(first)(ds)), vs)

  def addDocumentSymbol(first: Boolean)(vs: Seq[lsp.DocumentSymbol]): Unit =
    addBtf(uri => getInProject(uri).addDocumentSymbol(first), vs)

  def addFoldingRange(first: Boolean)(vs: Seq[lsp.FoldingRange]): Unit =
    addBtf(uri => getInProject(uri).addFoldingRange(first), vs)

  def addGotoDefinition(first: Boolean)(vs: Seq[lsp.GotoDefinition]): Unit =
    addSib(uri => getInProject(uri).addGotoDefinition(first), vs)
  def getGotoDefinitionProject(uri: String, pos: lsp4j.Position): Seq[lsp4j.LocationLink] = {
    val keyword = getIdentAtPos(uri, pos)
    (if (uri != file_uri) root.getGotoDefinition(None, keyword) else Seq()) ++
      answersFrom(uri).getGotoDefinition(Some(pos), keyword)
  }

  def addHoverHint(first: Boolean)(vs: Seq[lsp.HoverHint]): Unit =
    addSib(uri => getInProject(uri).addHoverHint(first), vs)
  def getHoverHintProject(uri: String, pos: lsp4j.Position): Seq[lsp4j.Hover] = {
    val keyword = getIdentAtPos(uri, pos)
    (if (uri != file_uri) root.getHoverHint(None, keyword) else Seq()) ++
      answersFrom(uri).getHoverHint(Some(pos), keyword)
  }

  def addInlayHint(first: Boolean)(vs: Seq[lsp.InlayHint]): Unit =
    addBtf(uri => getInProject(uri).addInlayHint(first), vs)

  def addSemanticHighlight(first: Boolean)(vs: Seq[lsp.SemanticHighlight]): Unit =
    addBtf(uri => getInProject(uri).addSemanticHighlight(first), vs)

  def addSignatureHelp(first: Boolean)(vs: Seq[lsp.SignatureHelp]): Unit =
    addSib(uri => getInProject(uri).addSignatureHelp(first), vs)
  override def getSignatureHelpProject(uri: String, keyword: String, pos: lsp4j.Position, range: Range): Seq[lsp4j.SignatureInformation] =
    (if (uri == file_uri) root.getSignatureHelp(None, Some((keyword, range))) else Seq()) ++
      answersFrom(uri).getSignatureHelp(Some(pos), Some((keyword, range)))


  def addFindReferences(first: Boolean)(vs: Seq[lsp.ReferenceTo]): Unit =
    addBtf(uri => getInProject(uri).addFindReferences(first), vs)
  def getFindReferencesProject(uri: String, pos: lsp4j.Position, includeDeclaration: Boolean, fromReferences: Boolean): Seq[lsp4j.Location] = {
    val refs = answersFrom(uri).getFindReferences(pos, includeDeclaration)
    if (!refs.isEmpty || !fromReferences) refs else {
      val defns = getGotoDefinitionProject(uri, pos)
      if (defns.length != 1) Nil
      else answersFrom(defns(0).getTargetUri).getFindReferences(defns(0).getTargetSelectionRange.getStart, includeDeclaration)
    }
  }

  def addSuggestionScopeRange(first: Boolean)(vs: Seq[lsp.SuggestionScopeRange]): Unit =
    addSib(uri => getInProject(uri).addSuggestionScopeRange(first), vs)

  def addCompletionProposal(first: Boolean)(vs: Seq[lsp.CompletionProposal]): Unit =
    addSib(uri => getInProject(uri).addCompletionProposal(first), vs)
  def getCompletionProposal(uri: String, pos: lsp4j.Position, @unused char: Option[String], @unused u: Unit) = {
    val m = answersFrom(uri)
    val scope: lsp.SuggestionScope = m.getSuggestionScopeRange(pos).head
    val c = m.content
    val ident = c.getIdentAtPos(pos)
    val start = ident.map(_._2.getStart).getOrElse(pos)
    // Get character
    val char = c.iterBackward(start).drop(1).find{ case (c, _) => c != ' ' }.map(_._1).getOrElse('\n')
    ((if (uri == file_uri) root.getCompletionProposal(scope, None, char) else Seq()) ++
      answersFrom(uri).getCompletionProposal(scope, Some(pos), char)).distinct
  }

  def getIdentAtPos(uri: String, pos: lsp4j.Position): Option[(String, Range)] =
    answersFrom(uri).content.getIdentAtPos(pos)

  /** The content of my file changed. Update the text in my local `LeafManager`. The coordinator
   * forwards the change to the roots that read this file, so that they can update their local
   * `LeafManager`s for it. */
  def handleContentChange(range: Range, text: String): Unit =
    root.handleContentChange(range, text)

  /** The `ProjectManager` of one of my leaves received a content change
   * message, update my local `LeafManager` instance to reflect that. */
  def handleChangeInLeaf(leaf: String, range: Range, text: String): Unit = {
    project match {
      case Left(project) => project.get(leaf) match {
        case None => coordinator.logger.error(s"handleChangeInLeaf called on project without leaf (${leaf})")
        case Some(v) => v.handleContentChange(range, text)
      }
      case _ => coordinator.logger.error("handleChangeInLeaf called on non-root")
    }
  }

  // A request waits until the record of this root is of the text that is current when the
  // request arrives. Completion does not wait, because typing triggers it: it is answered from
  // the record, whose positions follow the edits. The same holds for signature help.
  def getCodeLens(uri: String): Future[Seq[lsp4j.CodeLens]] =
    getInFuture(answersFrom(uri).getCodeLens())
  // Currently unused
  def getDiagnostics(uri: String): Future[Seq[lsp4j.Diagnostic]] =
    Future.successful(answersFrom(uri).getDiagnostic())
  def getInlayHints(uri: String): Future[Seq[lsp4j.InlayHint]] =
    getInFuture(answersFrom(uri).getInlayHint())
  def getSemanticHighlights(uri: String): Future[Seq[Lsp4jSemanticHighlight]] =
    getInFuture(answersFrom(uri).getSemanticHighlight())

  def getGotoDefinitions(uri: String, pos: lsp4j.Position): Future[Seq[lsp4j.LocationLink]] =
    getInFuture(getGotoDefinitionProject(uri, pos))
  def getHoverHints(uri: String, pos: lsp4j.Position): Future[Seq[lsp4j.Hover]] =
    getInFuture(getHoverHintProject(uri, pos))
  def getFindReferences(uri: String, pos: lsp4j.Position, includeDeclaration: Boolean, fromReferences: Boolean = true): Future[Seq[lsp4j.Location]] =
    getInFuture(getFindReferencesProject(uri, pos, includeDeclaration, fromReferences))
  def getRename(uri: String, pos: lsp4j.Position, newName: String): Future[lsp4j.WorkspaceEdit] =
    getInFuture({
      val references = getFindReferencesProject(uri, pos, true, true)
      answersFrom(uri).getRename(references, newName).orNull
    })

  def getDocumentSymbols(uri: String): Future[Seq[lsp4j.DocumentSymbol]] =
    getInFuture(answersFrom(uri).getDocumentSymbol())
  def getDocumentLinks(uri: String): Future[Seq[lsp4j.DocumentLink]] =
    getInFuture(answersFrom(uri).getDocumentLink())
  def getFoldingRanges(uri: String): Future[Seq[lsp4j.FoldingRange]] =
    getInFuture(answersFrom(uri).getFoldingRange())
  def getCompletionProposal(uri: String, pos: lsp4j.Position, char: Option[String]): Future[Seq[lsp4j.CompletionItem]] =
    Future.fromTry(scala.util.Try(getCompletionProposal(uri, pos, char, ())))
}

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import java.nio.file.Path
import ch.qos.logback.classic.Logger
import org.eclipse.lsp4j.{PublishDiagnosticsParams, Range}
import viper.server.frontends.lsp.ClientCoordinator

import scala.jdk.CollectionConverters._
import scala.collection.mutable.ArrayBuffer
import viper.server.frontends.lsp.file.FileContent
import viper.server.frontends.lsp.Lsp4jSemanticHighlight

import org.eclipse.lsp4j
import viper.silver.ast.utility.lsp
import viper.server.frontends.lsp.Common

case class Diagnostic(backendClassName: Option[String], position: lsp.RangePosition, message: String, severity: lsp4j.DiagnosticSeverity, cached: Boolean, errorMsgPrefix: Option[String]) extends lsp.HasRangePositions with lsp.BelongsToFile {
  override def rangePositions: Seq[lsp.RangePosition] = Seq(position)
  override def file: Path = position.file
}

trait Manager {
  val file: PathInfo
  val content: FileContent
  val coordinator: ClientCoordinator
  implicit def logger: Logger = coordinator.logger

  def addContainer(c: utility.LspContainer[_, _, _, _, _]): Unit
  def resetContainers(first: Boolean): Unit

  def getCodeLens(): Seq[lsp4j.CodeLens]
  def addCodeLens(first: Boolean)(vs: Seq[lsp.CodeLens]): Unit

  def getDiagnostic(): Seq[lsp4j.Diagnostic]
  def addDiagnostic(first: Boolean)(vs: Seq[Diagnostic]): Unit
  def replaceDiagnostics(first: Boolean, vs: Seq[Diagnostic]): Unit

  def getDocumentSymbol(): Seq[lsp4j.DocumentSymbol]
  def addDocumentSymbol(first: Boolean)(vs: Seq[lsp.DocumentSymbol]): Unit

  def getDocumentLink(): Seq[lsp4j.DocumentLink]

  def getFoldingRange(): Seq[lsp4j.FoldingRange]
  def addFoldingRange(first: Boolean)(vs: Seq[lsp.FoldingRange]): Unit

  def getGotoDefinition(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]): Seq[lsp4j.LocationLink]
  def addGotoDefinition(first: Boolean)(vs: Seq[lsp.GotoDefinition]): Unit

  def getHoverHint(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]): Seq[lsp4j.Hover]
  def addHoverHint(first: Boolean)(vs: Seq[lsp.HoverHint]): Unit

  def getInlayHint(): Seq[lsp4j.InlayHint]
  def addInlayHint(first: Boolean)(vs: Seq[lsp.InlayHint]): Unit

  def getSemanticHighlight(): Seq[Lsp4jSemanticHighlight]
  def addSemanticHighlight(first: Boolean)(vs: Seq[lsp.SemanticHighlight]): Unit

  def getSignatureHelp(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]): Seq[lsp4j.SignatureInformation]
  def addSignatureHelp(first: Boolean)(vs: Seq[lsp.SignatureHelp]): Unit

  def getSuggestionScopeRange(pos: lsp4j.Position): Seq[lsp.SuggestionScope]
  def addSuggestionScopeRange(first: Boolean)(vs: Seq[lsp.SuggestionScopeRange]): Unit

  def getCompletionProposal(scope: lsp.SuggestionScope, pos: Option[lsp4j.Position], char: Char): Seq[lsp4j.CompletionItem]
  def addCompletionProposal(first: Boolean)(vs: Seq[lsp.CompletionProposal]): Unit
}

/** Stores and handles all aspects relating the the lsp features:
 *  - CodeLens
 *  - Diagnostic
 *  - DocumentSymbol
 *  - DocumentLink
 *  - FoldingRange
 *  - GotoDefinition
 *  - HoverHint
 *  - InlayHint
 *  - SemanticHighlight
 *  - SignatureHelp
 *  - SuggestionScopeRange
 *  - CompletionProposal
 */
trait StandardManager extends Manager {
  private val containers: ArrayBuffer[utility.LspContainer[_, _, _, _, _]] = ArrayBuffer()

  def addContainer(c: utility.LspContainer[_, _, _, _, _]): Unit = containers.addOne(c)
  def resetContainers(first: Boolean): Unit = {
    containers.foreach(_.reset(first))
  }
  /** The diagnostics are not among `containers`: a new parse result replaces the other feature
    * data, but the diagnostics have their two parts, each replaced by the next of its kind. They
    * follow the edits like the rest.
    */
  def handleContentChange(range: Range, text: String): Unit = {
    content.handleChange(range, text)
    val moved = containers.toSeq :+ diagnosticContainer
    moved.foreach(_.resetModifiedFlag())
    moved.foreach(_.updatePositions(range, text))
  }

  private def add[V <: lsp.HasRangePositions](c: utility.LspContainer[_, _, V, _, _], first: Boolean, vs: Seq[V]): Unit = {
    vs foreach (v => c.receive(first, v))
    c.onUpdate()
  }


  // CodeLens
  type CodeLensContainer = utility.StageArrayContainer.ArrayContainer[lsp.CodeLens, lsp4j.CodeLens]
  val codeLensContainer: CodeLensContainer = utility.LspContainer(utility.CodeLensTranslator)
  containers.addOne(codeLensContainer)
  def getCodeLens() = codeLensContainer.get(())
  def addCodeLens(first: Boolean)(vs: Seq[lsp.CodeLens]): Unit = add(codeLensContainer, first, vs)

  // Diagnostic
  type DiagnosticContainer = utility.StageArrayContainer.ArrayContainer[Diagnostic, lsp4j.Diagnostic]
  val diagnosticContainer: DiagnosticContainer = utility.LspContainer(utility.DiagnosticTranslator, publishDiags)
  /** Publishes the file's diagnostics. For a file that is a root, only its own manager does: a
    * root that imports it has a manager for it too.
    */
  def publishDiags(): Unit = if (coordinator.publishes(this)) {
    coordinator.client.map{_.publishDiagnostics(new PublishDiagnosticsParams(file.file_uri, getDiagnostic().distinct.asJava))}
  }
  def getDiagnostic() = diagnosticContainer.get(())
  def addDiagnostic(first: Boolean)(vs: Seq[Diagnostic]): Unit = add(diagnosticContainer, first, vs)
  def removeDiagnostics() = diagnosticContainer.resetAll()
  /** Puts `vs` in place of the diagnostics of the parse (`first`) or of the verification, and
    * publishes the file's diagnostics.
    */
  def replaceDiagnostics(first: Boolean, vs: Seq[Diagnostic]): Unit = diagnosticContainer.replace(first, vs)

  // DocumentSymbol
  type DocumentSymbolContainer = utility.StageArrayContainer.ArrayContainer[lsp.DocumentSymbol, lsp4j.DocumentSymbol]
  val documentSymbolContainer: DocumentSymbolContainer = utility.LspContainer(utility.DocumentSymbolTranslator)
  containers.addOne(documentSymbolContainer)
  def getDocumentSymbol() = documentSymbolContainer.get(())
  def addDocumentSymbol(first: Boolean)(vs: Seq[lsp.DocumentSymbol]): Unit = add(documentSymbolContainer, first, vs)

  // DocumentLink
  def getDocumentLink() = documentSymbolContainer.all(_.imports.isDefined).map(ds =>
      new lsp4j.DocumentLink(Common.toRange(ds.selectionRange), ds.imports.get.toUri().toString())
    )

  // FoldingRange
  type FoldingRangeContainer = utility.StageArrayContainer.ArrayContainer[lsp.FoldingRange, lsp4j.FoldingRange]
  val foldingRangeContainer: FoldingRangeContainer = utility.LspContainer(utility.FoldingRangeTranslator)
  containers.addOne(foldingRangeContainer)
  def getFoldingRange() = foldingRangeContainer.get(())
  def addFoldingRange(first: Boolean)(vs: Seq[lsp.FoldingRange]): Unit = add(foldingRangeContainer, first, vs)

  // GotoDefinition
  type GotoDefinitionContainer = utility.StageRangeContainer.RangeContainer[lsp.GotoDefinition, lsp4j.LocationLink]
  val gotoDefinitionContainer: GotoDefinitionContainer = utility.LspContainer(utility.GotoDefinitionTranslator)
  containers.addOne(gotoDefinitionContainer)
  def getGotoDefinition(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]) = gotoDefinitionContainer.get((pos, keyword, false))
  def addGotoDefinition(first: Boolean)(vs: Seq[lsp.GotoDefinition]): Unit = add(gotoDefinitionContainer, first, vs)

  // HoverHint
  type HoverHintContainer = utility.StageRangeContainer.RangeContainer[lsp.HoverHint, lsp4j.Hover]
  val hoverHintContainer: HoverHintContainer = utility.LspContainer(utility.HoverHintTranslator)
  containers.addOne(hoverHintContainer)
  def getHoverHint(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]) = hoverHintContainer.get((pos, keyword, true))
  def addHoverHint(first: Boolean)(vs: Seq[lsp.HoverHint]): Unit = add(hoverHintContainer, first, vs)

  // InlayHint
  type InlayHintContainer = utility.StageArrayContainer.ArrayContainer[lsp.InlayHint, lsp4j.InlayHint]
  val inlayHintContainer: InlayHintContainer = utility.LspContainer(utility.InlayHintTranslator)
  containers.addOne(inlayHintContainer)
  def getInlayHint() = inlayHintContainer.get(())
  def addInlayHint(first: Boolean)(vs: Seq[lsp.InlayHint]): Unit = add(inlayHintContainer, first, vs)

  // SemanticHighlight
  type SemanticHighlightContainer = utility.StageArrayContainer.ArrayContainer[lsp.SemanticHighlight, Lsp4jSemanticHighlight]
  val semanticHighlightContainer: SemanticHighlightContainer = utility.LspContainer(utility.SemanticHighlightTranslator)
  containers.addOne(semanticHighlightContainer)
  def getSemanticHighlight() = semanticHighlightContainer.get(())
  def addSemanticHighlight(first: Boolean)(vs: Seq[lsp.SemanticHighlight]): Unit = add(semanticHighlightContainer, first, vs)

  // SignatureHelp
  type SignatureHelpContainer = utility.StageRangeContainer.RangeContainer[lsp.SignatureHelp, lsp4j.SignatureInformation]
  val signatureHelpContainer: SignatureHelpContainer = utility.LspContainer(utility.SignatureHelpTranslator)
  containers.addOne(signatureHelpContainer)
  def getSignatureHelp(pos: Option[lsp4j.Position], keyword: Option[(String, lsp4j.Range)]) = signatureHelpContainer.get((pos, keyword, false))
  def addSignatureHelp(first: Boolean)(vs: Seq[lsp.SignatureHelp]): Unit = add(signatureHelpContainer, first, vs)

  // SuggestionScopeRange
  type SuggestionScopeRangeContainer = utility.StageRangeContainer.RangeContainer[lsp.SuggestionScopeRange, lsp.SuggestionScope]
  val suggestionScopeRangeContainer: SuggestionScopeRangeContainer = utility.LspContainer(utility.SuggestionScopeRangeTranslator, expandOnBorder = true)
  containers.addOne(suggestionScopeRangeContainer)
  def getSuggestionScopeRange(pos: lsp4j.Position) = suggestionScopeRangeContainer.get((Some(pos), None, false))
  def addSuggestionScopeRange(first: Boolean)(vs: Seq[lsp.SuggestionScopeRange]): Unit = add(suggestionScopeRangeContainer, first, vs)


  // CompletionProposal
  type CompletionProposalContainer = utility.StageSuggestableContainer.SuggestableContainer[lsp.CompletionProposal, lsp4j.CompletionItem]
  val completionProposalContainer: CompletionProposalContainer = utility.LspContainer(utility.CompletionProposalTranslator, expandOnBorder = true)
  containers.addOne(completionProposalContainer)
  def getCompletionProposal(scope: lsp.SuggestionScope, pos: Option[lsp4j.Position], char: Char) = completionProposalContainer.get((scope, pos, char))
  def addCompletionProposal(first: Boolean)(vs: Seq[lsp.CompletionProposal]): Unit = add(completionProposalContainer, first, vs)
}

/** Stores and manages all lsp features for an imported file in a Viper project.
 *  Owned by the `ProjectManager` of the root file, which holds a `LeafManager` for all imported files.
 *  See documentation of `ClientCoordinator`.
*/
case class LeafManager(file: PathInfo, coordinator: ClientCoordinator, content: FileContent) extends StandardManager with FindReferencesManager {
  /** The version of this file that the last parse of the root read, or None if it read the file
    * from disk. Together, the managers of a project say which texts the root's record is of.
    */
  var parsed: Option[TextVersion] = None
}
object LeafManager {
  def apply(uri: String, content: String, coordinator: ClientCoordinator): LeafManager = {
    val file = PathInfo(uri)
    new LeafManager(file, coordinator, FileContent(file.path, content))
  }
}

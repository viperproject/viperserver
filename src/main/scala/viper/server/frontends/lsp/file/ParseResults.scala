// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import viper.server.frontends.lsp

import viper.silver.verifier.AbstractError
import viper.silver.ast.AbstractSourcePosition
import org.eclipse.lsp4j.Range
import org.eclipse.lsp4j
import viper.silver.ast.utility.lsp.RangePosition
import viper.silver.ast.utility.{lsp => silverLsp}
import viper.silver.ast.HasLineColumn
import viper.silver.ast.LineColumnPosition
import viper.silver.parser._

object VerificationPhase {
  sealed trait VerificationPhase {
    val order: Int
  }
  case object ParseStart extends VerificationPhase {
    override val order = 0
  }
  case object ParseEnd extends VerificationPhase {
    override val order = 1
  }
  case object TypeckEnd extends VerificationPhase {
    override val order = 2
  }
}

/** What the features need, worked out from the tree of one parse. Working it out takes time and
  * needs no state of the frontend, so it is done outside the coordinator's lock.
  */
case class Features(phase: VerificationPhase.VerificationPhase,
                    codeLenses: Seq[silverLsp.CodeLens],
                    documentSymbols: Seq[silverLsp.DocumentSymbol],
                    hoverHints: Seq[silverLsp.HoverHint],
                    gotoDefinitions: Seq[silverLsp.GotoDefinition],
                    references: Seq[silverLsp.ReferenceTo],
                    foldingRanges: Seq[silverLsp.FoldingRange],
                    inlayHints: Seq[silverLsp.InlayHint],
                    semanticHighlights: Seq[silverLsp.SemanticHighlight],
                    signatureHelps: Seq[silverLsp.SignatureHelp],
                    suggestionScopeRanges: Seq[silverLsp.SuggestionScopeRange],
                    completionProposals: Seq[silverLsp.CompletionProposal])

object Features {
  def of(typeckSuccess: Boolean, pProgram: PProgram, beginnerMode: Boolean): Features = {
    val phase = if (typeckSuccess) VerificationPhase.TypeckEnd
      else if (pProgram.errors.isEmpty) VerificationPhase.ParseEnd
      else VerificationPhase.ParseStart
    Features(
      phase,
      HasCodeLens(pProgram).toList,
      HasDocumentSymbol(pProgram).toList,
      HasHoverHints(pProgram).toList,
      HasGotoDefinitions(pProgram).toList,
      HasReferenceTos(pProgram).toList,
      HasFoldingRanges(pProgram).toList,
      HasInlayHints(pProgram, beginnerMode).toList,
      HasSemanticHighlights(pProgram).toList,
      HasSignatureHelps(pProgram).toList,
      HasSuggestionScopeRanges(pProgram).toList,
      HasCompletionProposals(pProgram).toList)
  }
}

/** What a parse and a verification have found, put into the form that the IDE gets: the feature
  * data of a parse's tree, and errors as diagnostics.
  */
trait ParseResults extends ProjectManager {
  /** the phase that the parse reached from whose tree the stored features were worked out */
  var lastPhase: Option[VerificationPhase.VerificationPhase] = None

  /** Puts what the features need in place of what is stored. A parse that stopped at an earlier
    * phase than the one that the stored features are from, because the text has an error, leaves
    * the features as they are: the IDE keeps what it has until the text parses again.
    */
  def replaceFeatures(fs: Features): Unit = {
    if (fs.phase == VerificationPhase.TypeckEnd || lastPhase.forall(_.order <= fs.phase.order)) {
      lastPhase = Some(fs.phase)
      resetContainers(true)
      addCodeLens(true)(fs.codeLenses)
      addDocumentSymbol(true)(fs.documentSymbols)
      addHoverHint(true)(fs.hoverHints)
      addGotoDefinition(true)(fs.gotoDefinitions)
      addFindReferences(true)(fs.references)
      addFoldingRange(true)(fs.foldingRanges)
      addInlayHint(true)(fs.inlayHints)
      addSemanticHighlight(true)(fs.semanticHighlights)
      addSignatureHelp(true)(fs.signatureHelps)
      addSuggestionScopeRange(true)(fs.suggestionScopeRanges)
      addCompletionProposal(true)(fs.completionProposals)
    }
  }

  /** how the IDE shows `err`: its kind in words, and as an error or as a warning */
  private def kindOf(err: AbstractError): (String, lsp4j.DiagnosticSeverity) = err.fullId match {
    case "typechecker.error" => ("Typechecker error", lsp4j.DiagnosticSeverity.Error)
    case "parser.error" => ("Parser error", lsp4j.DiagnosticSeverity.Error)
    case "typechecker.warning" => ("Typechecker warning", lsp4j.DiagnosticSeverity.Warning)
    case "parser.warning" => ("Parser warning", lsp4j.DiagnosticSeverity.Warning)
    case "verifier.warning" => ("Verification warning", lsp4j.DiagnosticSeverity.Warning)
    case _ => ("Verification error", lsp4j.DiagnosticSeverity.Error)
  }

  /** whether the IDE shows `err` as an error, and not as a warning */
  def isError(err: AbstractError): Boolean = kindOf(err)._2 == lsp4j.DiagnosticSeverity.Error

  /** whether `err` is a syntax error */
  def isParserError(err: AbstractError): Boolean = err.fullId == "parser.error"

  /** the diagnostics for `errors`, as the IDE shows them */
  def toDiagnostics(backendClassName: Option[String], errors: Seq[AbstractError], errorMsgPrefix: Option[String] = None): Seq[Diagnostic] = {
    val errMsgPrefixWithWhitespace = errorMsgPrefix.map(s => s"$s ").getOrElse("")
    errors.map(err => {
      coordinator.logger.info(s"Handling error ${err.toString()}")
      val (errorType, severity) = kindOf(err)

      val range = err.pos match {
        case sp: AbstractSourcePosition => lsp.Common.toRange(sp)
        case pos => {
          val start = lsp.Common.toPosition(pos)
          new Range(start, start)
        }
      }
      val rp = err.pos match {
        case sp: AbstractSourcePosition => RangePosition(sp.file, sp.start, sp.end.getOrElse(sp.start))
        case pos: HasLineColumn => RangePosition(path, pos, pos)
        case _ => RangePosition(path, LineColumnPosition(1, 1), LineColumnPosition(1, 1))
      }

      val errFullId = if(err.fullId != null) s"[${err.fullId}] " else ""
      val backendString = if (backendClassName.isDefined) s" [${backendClassName.get}]" else ""
      coordinator.logger.debug(s"$errorType:$backendString $errFullId" +
        s"${range.getStart.getLine + 1}:${range.getStart.getCharacter + 1} $errMsgPrefixWithWhitespace${err.readableMessage}s")

      val cachFlag: String = if(err.cached) " (cached)" else ""
      val message = s"$errMsgPrefixWithWhitespace${err.readableMessage}$cachFlag"
      Diagnostic(backendClassName, rp, message, severity, err.cached, errorMsgPrefix)
    })
  }
}

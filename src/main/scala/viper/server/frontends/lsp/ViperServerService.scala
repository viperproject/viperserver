// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2020 ETH Zurich.

package viper.server.frontends.lsp

import ch.qos.logback.classic.Logger
import viper.server.ViperConfig
import viper.server.core.{VerificationExecutionContext, ViperCoreServer}
import viper.server.utility.ReformatterAstGenerator
import viper.server.vsi.DefaultVerificationServerStart
import viper.silver.parser.ReformatPrettyPrinter
import viper.silver.ast.utility.FileLoader


class ViperServerService(config: ViperConfig)(override implicit val executor: VerificationExecutionContext)
  extends ViperCoreServer(config)(executor) with DefaultVerificationServerStart {

  /** Formats `file`, whose text `loader` provides. This is a parse: it empties Silver's list of
    * translation errors at its start, so it must not overlap another parse.
    */
  def reformatFile(file: String, localLogger: Option[Logger] = None, loader: Option[FileLoader] = None): Option[String] = {
    val logger = combineLoggers(localLogger)
    logger.debug("Requesting ViperServer to create a reformatted file.");

    val ast_generator = new ReformatterAstGenerator(logger);
    val parse_ast = ast_generator.generateViperParseAst(file, loader);
    parse_ast match {
      case Some(p) => Some(ReformatPrettyPrinter.showProgram(p))
      case _ => {
        logger.error("Failed to generate parse AST for reformatting the program.")
        None
      }
    }
  }

  def isSupportedType(t: String): Boolean = {
    if (t == null) {
      return false
    }
    t.toLowerCase() == "carbon" || t.toLowerCase() == "silicon" || t.toLowerCase() == "other"
  }

  def supportedTypes(): String = {
    "'carbon', 'silicon', 'other'"
  }
}

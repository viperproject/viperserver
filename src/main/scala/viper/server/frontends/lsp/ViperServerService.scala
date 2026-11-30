// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2020 ETH Zurich.

package viper.server.frontends.lsp

import ch.qos.logback.classic.Logger
import viper.server.ViperConfig
import viper.server.core.{Job, JobListener, VerificationExecutionContext, ViperBackendConfig, ViperCoreServer}
import viper.server.utility.ReformatterAstGenerator
import viper.server.utility.Helpers.validateViperFile
import viper.server.vsi.DefaultVerificationServerStart
import viper.silver.ast.Program
import viper.silver.parser.ReformatPrettyPrinter
import viper.silver.ast.utility.FileLoader

import scala.concurrent.Future

class ViperServerService(config: ViperConfig)(override implicit val executor: VerificationExecutionContext)
  extends ViperCoreServer(config)(executor) with DefaultVerificationServerStart {

  /** Starts a parse of `file` that reports to `listener`. None if the file cannot be read or the
    * server is busy.
    */
  def constructAst(file: String, backend: ViperBackendConfig, listener: JobListener[Option[Program]],
                   localLogger: Option[Logger] = None, loader: Option[FileLoader]): Option[Job[Option[Program]]] = {
    val logger = combineLoggers(localLogger)
    logger.debug("Requesting ViperServer to start new job...")

    if (!validateViperFile(file)) {
      logger.debug(s"file not found: $file")
      return None
    }

    requestAst(file, backend, listener, localLogger, loader)
  }

  /** Books a verification of the program that `program` yields, e.g. the one that a parse
    * constructs (see `Job.programOf`). The verification reports to `listener`, and a cancel
    * frees its slot at once. None if the server is busy.
    */
  def verifyAst(program: Future[Option[Program]], file: String, backend: ViperBackendConfig, listener: JobListener[Unit],
                localLogger: Option[Logger] = None): Option[Job[Unit]] =
    verify(file, backend, program, listener, localLogger, freeSlotOnCancel = true)

  def reformatFile(file: String, localLogger: Option[Logger] = None): Option[String] = {
    val logger = combineLoggers(localLogger)
    logger.debug("Requesting ViperServer to create a reformatted file.");

    val ast_generator = new ReformatterAstGenerator(logger);
    val parse_ast = ast_generator.generateViperParseAst(file);
    parse_ast match {
      case Some(p) => Some(ReformatPrettyPrinter.showProgram(p))
      case _ => {
        logger.error("Failed to generate parse AST for reformatting the program.")
        None
      }
    }
  }

  /** Stops `job` without waiting for it. Returns whether this call has stopped it. */
  def stopVerification(job: Job[Unit], localLogger: Option[Logger] = None): Boolean = {
    val stopped = job.cancel()
    if (stopped) {
      combineLoggers(localLogger).info(s"verification stopped for job #${job.id}")
    }
    stopped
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

// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2020 ETH Zurich.

package viper.server.core

import akka.Done
import akka.actor.ActorRef
import akka.util.Timeout
import ch.qos.logback.classic.Logger
import viper.server.ViperConfig
import viper.server.vsi.{AstHandle, AstJobId, Envelope, VerJobId, VerificationServer}
import viper.silver.ast.Program
import viper.silver.ast.utility.FileLoader
import viper.silver.logger.ViperLogger

import scala.concurrent.duration._
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.language.postfixOps

abstract class ViperCoreServer(val config: ViperConfig)(implicit val executor: VerificationExecutionContext) extends VerificationServer with ViperPost {

  override type AST = Program

  // --- VCS : Configuration ---

  override lazy val askTimeout: Timeout = Timeout(config.actorCommunicationTimeout() milliseconds)

  /** global logger that should be used for the server's entire lifetime. Log messages are reported to the global logger as well as local one (if they exist) */
  val globalLogger: Logger = getGlobalLogger(config)

  /** allows subclasses to return their own global logger */
  def getGlobalLogger(config: ViperConfig): Logger = {
    val logger = ViperLogger("ViperServerLogger", config.getLogFileWithGuarantee, config.logLevel())
    println(s"Writing [level:${config.logLevel()}] logs into " +
      s"${if (!config.logFile.isSupplied) "(default) " else ""}journal: ${logger.file.get}")
    logger.get
  }

  def combineLoggers(localLogger: Option[Logger]): Logger = {
    localLogger match {
      case Some(ll) => MultiLogger("Combined logger for ViperCoreServer", Seq(globalLogger, ll)).get
      case _ => globalLogger
    }
  }

  /** Configures an instance of ViperCoreServer.
    *
    * This function must be called before any other. Calling any other function before this one
    * will result in an IllegalStateException.
    */
  def start(): Future[Done] = {
    ViperCache.initialize(globalLogger, config.backendSpecificCache(), config.cacheFile.toOption)
    start(config.maximumActiveJobs()) map { _ =>
      globalLogger.info(s"ViperCoreServer has started.")
      Done
    }
  }

  def requestAst(file: String, backend_config: ViperBackendConfig, localLogger: Option[Logger] = None, loader: Option[FileLoader] = None): AstJobId = {
    require(config != null)
    val logger = combineLoggers(localLogger)
    val args: List[String] = backend_config.toList
    val task_backend = new AstWorker(file, args, logger, config, loader)(executor)
    val ast_id = initializeAstConstruction(task_backend)

    if (ast_id.id >= 0) {
      logger.info(s"AST process #${ast_id.id} has successfully started.")
    } else {
      logger.error(s"Could not start AST process. " +
        s"The maximum number of active AST jobs are currently running (${ver_jobs.MAX_ACTIVE_JOBS}).")
    }
    ast_id
  }

  def verifyWithAstJob(programId: String, ast_id: AstJobId, backend_config: ViperBackendConfig, localLogger: Option[Logger] = None): VerJobId = {
    val logger = combineLoggers(localLogger)

    if (!isRunning) throw new IllegalStateException("Instance of VerificationServer already stopped")
    require(backend_config != null)

    val args: List[String] = backend_config.toList

    ast_jobs.lookupJob(ast_id) match {
      case Some(handle_future) =>
        val task_backend_maybe_fut: Future[Option[VerificationWorker]] =
          handle_future.map((handle: AstHandle[Option[Program]]) => {
            val program_maybe_fut: Future[Option[Program]] = handle.artifact
            program_maybe_fut.map(_.map(new VerificationWorker(args, programId, _, logger, config)(executor))).recover({
              case e: Throwable =>
                logger.error(s"### An exception has occurred while constructing Viper AST: $e")
                throw e
            })
          }).flatten

        initializeVerificationProcess(task_backend_maybe_fut, Some(ast_id))

      case None =>
        logger.error(s"Could not start verification process for non-existent $ast_id")
        VerJobId(-1)
    }
  }

  /** Verifies a Viper AST using the specified backend.
    *
    * Expects a non-null backend config and Viper AST.
    * */
  def verify(programId: String, backend_config: ViperBackendConfig, program: Program, localLogger: Option[Logger] = None): VerJobId = {
    require(program != null && backend_config != null)

    val logger = combineLoggers(localLogger)

    val args: List[String] = backend_config.toList
    val task_backend = new VerificationWorker(args, programId, program, logger, config)(executor)
    val ver_id = initializeVerificationProcess(Future.successful(Some(task_backend)), None)

    if (ver_id.id >= 0) {
      logger.info(s"Verification process #${ver_id.id} has successfully started.")
    } else {
      logger.error(s"Could not start verification process. " +
        s"The maximum number of active verification jobs are currently running (${ver_jobs.MAX_ACTIVE_JOBS}).")
    }
    ver_id
  }

  // --- Jobs that report to a listener ---
  // They are run by a `JobEngine` and have nothing to do with the jobs above, which have ids and
  // streams: `--maximumActiveJobs` applies to each of the two on its own.

  private val lifecycleLock = new Object
  // both guarded by `lifecycleLock`:
  /** created by the first submission after a `start`, given up by `stop` */
  private var engine: JobEngine = _
  /** the result of the last `stop` */
  private var stopResult: Future[List[String]] = _

  private[server] def jobEngine: JobEngine = lifecycleLock.synchronized {
    if (!isRunning) {
      throw new IllegalStateException("Instance of ViperCoreServer already stopped")
    }
    if (engine == null) {
      engine = new JobEngine(config.maximumActiveJobs(), runnable => executor.execute(runnable), (e: Envelope) => unpack(e),
        logJobError, logJobWarning, cancelLimit)
    }
    engine
  }

  /** where a listener that throws is logged */
  private[server] def logJobError(what: String, cause: Throwable): Unit = globalLogger.error(what, cause)
  /** where a cancelled job is logged whose task does not return */
  private[server] def logJobWarning(what: String): Unit = globalLogger.warn(what)
  /** how long the task of a cancelled job may take to return before that is logged */
  private[server] def cancelLimit: FiniteDuration = JobEngine.defaultLimit

  /** Parses, type-checks and translates `file`. The job starts at once and reports to `listener`.
    * Its result is the program, or None if the file has errors, which are reported as messages.
    * Returns None if as many AST jobs are active as `--maximumActiveJobs` allows. Throws
    * `IllegalStateException` if the server is not running. If the job cannot be started, e.g.
    * because the executor has been shut down, the call throws, nothing is left behind and the
    * listener is not called.
    */
  def requestAst(file: String, backend_config: ViperBackendConfig, listener: JobListener[Option[Program]],
                 localLogger: Option[Logger], loader: Option[FileLoader]): Option[Job[Option[Program]]] = {
    require(config != null)
    val logger = combineLoggers(localLogger)
    val task = new AstWorker(file, backend_config.toList, logger, config, loader)(executor)
    val job = jobEngine.submit(JobKind.Ast, task, listener, freeSlotOnCancel = false)
    job match {
      case Some(j) => logger.info(s"AST process #${j.id} has successfully started.")
      case None => logger.error(s"Could not start AST process. " +
        s"The maximum number of active AST jobs are currently running (${config.maximumActiveJobs()}).")
    }
    job
  }

  /** Verifies `program` with the given backend. The job starts at once and reports to `listener`.
    * Returns None if as many verification jobs are active as `--maximumActiveJobs` allows; throws
    * like `requestAst`.
    *
    * @param freeSlotOnCancel whether a cancel of the job frees its slot at once instead of when
    *                         the backend's teardown has finished; a job that takes the slot can
    *                         then run while the cancelled one is still tearing down
    */
  def verify(programId: String, backend_config: ViperBackendConfig, program: Program, listener: JobListener[Unit],
             localLogger: Option[Logger], freeSlotOnCancel: Boolean): Option[Job[Unit]] = {
    require(program != null && backend_config != null)
    val logger = combineLoggers(localLogger)
    val task = new VerificationWorker(backend_config.toList, programId, program, logger, config)(executor)
    logged(jobEngine.submit(JobKind.Verification, task, listener, freeSlotOnCancel), logger)
  }

  /** Verifies the program that `program` yields, e.g. the one that an AST job constructs (see
    * `Job.programOf`). The job is accepted or refused in this call, and from then on it holds its
    * slot and can be cancelled. It starts when the program is there. It ends as `Completed`
    * without having reported anything if there is none, as `Failed` if `program` fails, and as
    * `Cancelled` if `program` is the result of a job that was cancelled.
    */
  def verify(programId: String, backend_config: ViperBackendConfig, program: Future[Option[Program]], listener: JobListener[Unit],
             localLogger: Option[Logger], freeSlotOnCancel: Boolean): Option[Job[Unit]] = {
    require(program != null && backend_config != null)
    val logger = combineLoggers(localLogger)
    val args = backend_config.toList
    val mkTask = (p: Program) => new VerificationWorker(args, programId, p, logger, config)(executor)
    logged(jobEngine.submitWaiting(JobKind.Verification, program, mkTask, (), listener, freeSlotOnCancel), logger)
  }

  private def logged(job: Option[Job[Unit]], logger: Logger): Option[Job[Unit]] = {
    job match {
      case Some(j) => logger.info(s"Verification process #${j.id} has successfully started.")
      case None => logger.error(s"Could not start verification process. " +
        s"The maximum number of active verification jobs are currently running (${config.maximumActiveJobs()}).")
    }
    job
  }

  override def streamMessages(jid: VerJobId, clientActor: ActorRef, include_ast: Boolean): Option[Future[Done]] = {
    globalLogger.info(s"Streaming results for job #${jid.id}.")
    super.streamMessages(jid, clientActor, include_ast)
  }
  override def streamMessages(jid: AstJobId, clientActor: ActorRef): Option[Future[Done]] = {
    globalLogger.info(s"Streaming results for job #${jid.id}.")
    super.streamMessages(jid, clientActor)
  }

  def flushCache(localLogger: Option[Logger] = None): Boolean = {
    val logger = combineLoggers(localLogger)
    if(!isRunning) {
      throw new IllegalStateException("Instance of ViperCoreServer already stopped")
    }
    val res = ViperCache.resetCache()
    logger.info(s"The cache has been flushed.")
    res
  }

  /** if a file path is provided, only the cache for the particular file is flushed */
  def flushCachePartially(backendAndFilePath: Option[(String, String)], localLogger: Option[Logger] = None): Boolean = {
    val logger = combineLoggers(localLogger)
    backendAndFilePath match {
      case Some((backend, file)) =>
        logger.info(s"Requesting ViperServer to flush the cache for backend $backend and file $file...")
        val flushed_file_opt = ViperCache.forgetFile(backend, file)

        if (flushed_file_opt.isDefined) {
          logger.debug(s"ViperServer has confirmed that the cache for backend $backend and file $file has been flushed.")
        } else {
          logger.debug(s"Error while requesting ViperServer to flush the cache for backend $backend and $file: not found.")
        }
        flushed_file_opt.isDefined
      case None =>
        logger.info("Flush entire cache...")
        flushCache(localLogger)
    }
  }

  /** Stops the server; see `stop(limit)` with a limit of five seconds. */
  override def stop(): Future[List[String]] = stop(JobEngine.defaultLimit)

  /** Stops the server: all jobs are cancelled and no job is accepted afterwards. The actor system
    * and the executor are not terminated; they are the responsibility of the caller.
    *
    * For the jobs that report to a listener the returned future waits until their tasks have
    * returned, but no longer than `limit`, and it then names the ones that have not. A second
    * call returns the future of the first. Throws `IllegalStateException` on a server that was
    * never started.
    */
  def stop(limit: FiniteDuration): Future[List[String]] = {
    val promise = Promise[List[String]]()
    val earlierOrMine = lifecycleLock.synchronized {
      if (!isRunning) {
        if (stopResult == null) {
          throw new IllegalStateException("Instance of ViperCoreServer already stopped")
        }
        Left(stopResult)
      } else {
        globalLogger.info(s"Stopping ViperCoreServer")
        stopResult = promise.future
        val mine = engine
        // a server that is started again gets a new one:
        engine = null
        Right((mine, super.stop()))
      }
    }
    earlierOrMine match {
      case Left(earlier) => earlier
      case Right((mine, streamJobs)) =>
        // outside the lock: cancelling a job runs whatever reacts to its end
        val listenerJobs = if (mine == null) Future.successful(Nil) else mine.stop(limit)
        promise.completeWith(streamJobs.transformWith(replies =>
          listenerJobs.transform(names => replies.map(_ ++ names.getOrElse(Nil)))(ExecutionContext.parasitic)
        )(ExecutionContext.parasitic))
        promise.future
    }
  }
}

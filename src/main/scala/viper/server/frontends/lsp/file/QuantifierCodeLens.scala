// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this
// file, You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2011-2024 ETH Zurich.

package viper.server.frontends.lsp.file

import scala.collection.mutable.HashMap

import viper.silver.ast.utility.lsp._
import viper.silver.ast.LineColumnPosition
import java.nio.file.Paths
import scala.collection.mutable.HashSet
import java.util.concurrent.{CompletableFuture, TimeUnit}
import scala.concurrent.ExecutionContext

trait QuantifierCodeLens extends ProjectAware {
  implicit val ec: ExecutionContext

  // Quantifier chosen triggers
  private val quantifierMap: HashMap[RangePosition, ((Int, Int), Int, Int, Int)] = HashMap()

  def quantToPos(quantifier: String): Option[RangePosition] = {
    val filePos = quantifier.stripPrefix("prog.").split('@')
    if (filePos.length != 5) return None
    (filePos(1).toIntOption, filePos(2).toIntOption, filePos(3).toIntOption, filePos(4).toIntOption) match {
      case (Some(startLine), Some(startCol), Some(endLine), Some(endCol)) => {
        val path = Paths.get(filePos(0))
        val pos = RangePosition(path, LineColumnPosition(startLine, startCol), LineColumnPosition(endLine, endCol))
        Some(pos)
      }
      case _ => None
    }
  }

  def handleQuantifierInstantiations(quantifier: String, instantiations: Int, maxGen: Int, maxCost: Int): Unit = {
    quantToPos(quantifier) match {
      case None => coordinator.logger.error(s"Got QIs, but unknown quantifier: ${quantifier}")
      case Some(pos) => {
        val uri = pos.file.toUri().toString()
        getInProjectOpt(uri).foreach(setQIsInFile(_, pos, instantiations, maxGen, maxCost))
      }
    }
  }
  private object Locker
  def setQIsInFile(m: LeafManager, pos: RangePosition, instantiations: Int, maxGen: Int, maxCost: Int) = {
    def newCl() = CodeLens(pos, s"Instantiations $instantiations, Max generation $maxGen, Max cost $maxCost")
    Locker.synchronized {
      val idx = quantifierMap.get(pos) match {
        case None => Some(m.codeLensContainer.receive(false, newCl()))
        case Some((_, oldInsts, oldMaxGen, oldMaxCost)) if instantiations == oldInsts && maxGen == oldMaxGen && maxCost == oldMaxCost =>
          None
        case Some((idx, _, _, _)) => {
          val updated = m.codeLensContainer.update(false, idx, _ => newCl())
          if (updated) Some(idx)
          else {
            Some(m.codeLensContainer.receive(false, newCl()))
          }
        }
      }
      idx.foreach(idx => {
        quantifierMap.update(pos, (idx, instantiations, maxGen, maxCost))
        scheduleRefresh(pos.file.toUri().toString())
      })
    }
  }

  private def doRefresh(): Unit = {
    Locker.synchronized {
      // the IDE fetches code lenses again only when it is asked to
      if (changed.nonEmpty) coordinator.client.foreach(_.refreshCodeLenses())
      changed.clear()
      lastRefresh = System.currentTimeMillis()
    }
  }
  private val changed: HashSet[String] = HashSet()
  private var lastRefresh: Long = 0
  private val refreshRate: Long = 1000
  private def scheduleRefresh(uri: String) = {
    val wasEmpty = changed.isEmpty
    changed.addOne(uri)
    if (wasEmpty) {
      val delta = System.currentTimeMillis() - lastRefresh
      if (delta > refreshRate) {
        doRefresh()
      } else {
        // the JDK keeps the time on a thread of its own and hands the refresh to `ec` when it is over
        CompletableFuture.delayedExecutor(refreshRate - delta, TimeUnit.MILLISECONDS, (r: Runnable) => ec.execute(r))
          .execute(() => doRefresh())
      }
    }
  }
}

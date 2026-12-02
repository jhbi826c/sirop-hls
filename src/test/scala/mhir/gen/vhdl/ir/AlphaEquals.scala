package mhir.gen.vhdl.ir

import mhir.ir._
import mhir.canonicalize._

import scala.collection.immutable.ListMap

object AlphaEquals {

  def sbuild(a: GenStmBuild, b: GenStmBuild): Boolean = {
    if (a == b) {
      return true
    }
    if (keys(a.intermediates).map(_.typ) != keys(b.intermediates).map(_.typ)) {
      return false
    }
    // TODO! Use keys() instead of .keys here
    if (a.producers.keys.map(_.typ) != b.producers.keys.map(_.typ)) {
      return false
    }
    val newNames = a.intermediates.map({ case (x, _) => x.freshCopy })
    val aRenamings =
      a.intermediates.map({ case (x, _) => x }).zip(newNames).toMap
    val bRenamings =
      b.intermediates.map({ case (x, _) => x }).zip(newNames).toMap
    AlphaEquals.expr(a.data, b.data, aRenamings, bRenamings) &&
    AlphaEquals.expr(a.valid, b.valid, aRenamings, bRenamings) &&
    a.intermediates.values
      .zip(b.intermediates.values)
      .forall({ case (a, b) =>
        AlphaEquals.intermediate(a, b, aRenamings, bRenamings)
      }) &&
    a.producers.toSeq
      .zip(b.producers.toSeq)
      .forall({ case ((ax, (ap, aReady)), (bx, (bp, bReady))) =>
        ax == bx &&
        ap == bp &&
        AlphaEquals.expr(aReady, bReady, aRenamings, bRenamings)
      })
  }

  private def intermediate(
      a: Intermediate,
      b: Intermediate,
      aRenamings: Map[Param, Param],
      bRenamings: Map[Param, Param]
  ): Boolean = {
    if (a == b) {
      return true
    }
    a match {
      case a: SequentialIntermediate =>
        b match {
          case b: SequentialIntermediate =>
            AlphaEquals.sequentialIntermediate(a, b, aRenamings, bRenamings)
          case _ =>
            false
        }
      case ForGenerateIntermediate(aLoopVars, aLoopBounds, aBody) =>
        b match {
          case ForGenerateIntermediate(bLoopVars, bLoopBounds, bBody) =>
            if (aLoopVars.size != bLoopVars.size) {
              return false
            }
            if (aLoopBounds != bLoopBounds) {
              return false
            }
            val newNames = aLoopVars.map(_.freshCopy)
            val aVarRenamings = aLoopVars.zip(newNames).toMap
            val bVarRenamings = bLoopVars.zip(newNames).toMap
            val aRenamingsInner = aRenamings ++ aVarRenamings
            val bRenamingsInner = bRenamings ++ bVarRenamings
            intermediate(aBody, bBody, aRenamingsInner, bRenamingsInner)
          case _ =>
            false
        }
      case BlockIntermediate(aLocals, aBody) =>
        b match {
          case BlockIntermediate(bLocals, bBody) =>
            if (keys(aLocals).map(_.typ) != keys(bLocals).map(_.typ)) {
              return false
            }
            val newNames = keys(aLocals).map(_.freshCopy)
            val aLocalRenamings = keys(aLocals).zip(newNames).toMap
            val bLocalRenamings = keys(bLocals).zip(newNames).toMap
            val aRenamingsInner = aRenamings ++ aLocalRenamings
            val bRenamingsInner = bRenamings ++ bLocalRenamings
            intermediate(aBody, bBody, aRenamingsInner, bRenamingsInner) &&
            aLocals.values
              .zip(bLocals.values)
              .forall({ case (a, b) =>
                intermediate(a, b, aRenamingsInner, bRenamingsInner)
              })
          case _ =>
            false
        }
      case a: IpBlockInst =>
        b match {
          case b: IpBlockInst =>
            a.map(_.subPreserveType(aRenamings.toMap[Expr, Expr])) ==
              b.map(_.subPreserveType(bRenamings.toMap[Expr, Expr]))
          case _ =>
            false
        }
      case ExprAccumulator(aInit, aNext) =>
        b match {
          case ExprAccumulator(bInit, bNext) =>
            sequentialIntermediate(aNext, bNext, aRenamings, bRenamings) &&
            sequentialIntermediate(aInit, bInit, aRenamings, bRenamings)
          case _ =>
            false
        }
      case VecWriteAccumulator(aCond, aIndex, aValue) =>
        b match {
          case VecWriteAccumulator(bCond, bIndex, bValue) =>
            expr(aCond, bCond, aRenamings, bRenamings) &&
            expr(aIndex, bIndex, aRenamings, bRenamings) &&
            expr(aValue, bValue, aRenamings, bRenamings)
          case _ =>
            false
        }
      case VecShiftLeftAccumulator(aLen, aInit, aIncoming) =>
        b match {
          case VecShiftLeftAccumulator(bLen, bInit, bIncoming) =>
            aLen == bLen &&
            expr(aIncoming, bIncoming, aRenamings, bRenamings) &&
            sequentialIntermediate(aInit, bInit, aRenamings, bRenamings)
          case _ =>
            false
        }
    }
  }

  private def sequentialIntermediate(
      a: SequentialIntermediate,
      b: SequentialIntermediate,
      aRenamings: Map[Param, Param],
      bRenamings: Map[Param, Param]
  ): Boolean = {
    if (a == b) {
      return true
    }
    a match {
      case FunctionIntermediate(aParams, aLocals, aOutput) =>
        b match {
          case FunctionIntermediate(bParams, bLocals, bOutput) =>
            if (aParams.map(_.typ) != bParams.map(_.typ)) {
              return false
            }
            if (keys(aLocals).map(_.typ) != keys(bLocals).map(_.typ)) {
              return false
            }
            val newParamNames = aParams.map(_.freshCopy)
            val aParamRenamings = aParams.zip(newParamNames).toMap
            val bParamRenamings = bParams.zip(newParamNames).toMap
            val newLocalNames = keys(aLocals).map(_.freshCopy)
            val aLocalRenamings = keys(aLocals).zip(newLocalNames).toMap
            val bLocalRenamings = keys(bLocals).zip(newLocalNames).toMap
            val innerARenamings =
              aRenamings ++ aParamRenamings ++ aLocalRenamings
            val innerBRenamings =
              bRenamings ++ bParamRenamings ++ bLocalRenamings
            expr(aOutput, bOutput, innerARenamings, innerBRenamings) &&
            aLocals.values
              .zip(bLocals.values)
              .forall({ case (a, b) =>
                val ar = innerARenamings
                val br = innerBRenamings
                this.sequentialIntermediate(a, b, ar, br)
              })
          case _ =>
            false
        }
      case a: SimpleIntermediate =>
        b match {
          case b: SimpleIntermediate =>
            a.map(_.subPreserveType(aRenamings.toMap[Expr, Expr])) ==
              b.map(_.subPreserveType(bRenamings.toMap[Expr, Expr]))
          case _ =>
            false
        }
    }
  }

  private def sequentialIntermediate(
      a: Option[SequentialIntermediate],
      b: Option[SequentialIntermediate],
      aRenamings: Map[Param, Param],
      bRenamings: Map[Param, Param]
  ): Boolean = {
    (a, b) match {
      case (Some(a), Some(b)) =>
        sequentialIntermediate(a, b, aRenamings, bRenamings)
      case (None, None) =>
        true
      case (Some(_), None) | (None, Some(_)) =>
        false
    }
  }

  private def expr(
      a: Expr,
      b: Expr,
      aRenamings: Map[Param, Param],
      bRenamings: Map[Param, Param]
  ): Boolean = {
    a.subPreserveType(aRenamings.toMap[Expr, Expr]) ==
      b.subPreserveType(bRenamings.toMap[Expr, Expr])
  }

  private def keys[K, V](m: ListMap[K, V]): Seq[K] = {
    // m.keys doesn't seem to return the values in order, in some cases (?!)
    m.toSeq.map({ case (k, _) => k })
  }
}

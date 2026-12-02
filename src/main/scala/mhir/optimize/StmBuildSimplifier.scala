package mhir.optimize

import com.typesafe.scalalogging.Logger
import mhir.canonicalize._
import mhir.ir._
import mhir.logging.time
import mhir.optimize.{PartialEvalPass => PE}
import mhir.sugar.{ExprLowering, ReshapeData}
import mhir.typecheck.TypeCheck

import scala.annotation.tailrec

sealed trait StmBuildSimplifier {
  def enabled: Boolean

  def simplify(stm: StmBuild, skipConst: Boolean = false)(
      facts: FactSet = FactSet()
  ): StmBuild

  protected def partialEvalStmBuild(
      s: StmBuild
  )(implicit facts: FactSet): StmBuild = {
    val newAnnotations = s.annotations.map(_.map(PE.partialEval))
    StmBuild(
      PE.partialEval(s.n),
      PE.partialEval(s.delay),
      PE.partialEval(s.initData),
      PE.partialEval(s.nextData),
      PE.partialEval(s.valid),
      s.accumulators.map({ case (x, (z, next, delay)) =>
        val newZ = PE.partialEval(z)
        val newNext = PE.partialEval(next)
        val newDelay = PE.partialEval(delay)
        x -> (newZ, newNext, newDelay)
      }),
      s.producers.map({ case (x, (s, ready, delay)) =>
        // Don't re-traverse input streams: they've already been
        // simplified
        val newReady = PE.partialEval(ready)
        val newDelay = PE.partialEval(delay)
        x -> (s, newReady, newDelay)
      })
    )(annotations = newAnnotations).tchk().asInstanceOf[StmBuild]
  }
}

object StmBuildSimplifier {
  def apply(enabled: Boolean = true): StmBuildSimplifier = {
    if (enabled) EnabledStmBuildSimplifier else DisabledStmBuildSimplifier
  }
}

/** Transformation that combines many different simplifications.
  *
  * Simplification should make the expression easier to analyze. In some cases
  * it may make the hardware a bit worse (e.g., by distributing a product over a
  * sum).
  */
object EnabledStmBuildSimplifier extends StmBuildSimplifier {

  private implicit val logger: Logger = Logger(getClass.getName)

  override def enabled: Boolean = true

  /** Perform common-sense simplifications that should pretty much always be
    * beneficial, like partially evaluating and removing unused accumulator
    * elements.
    */
  override def simplify(
      stm: StmBuild,
      skipConst: Boolean = false
  )(facts: FactSet = FactSet()): StmBuild = {
    logger.trace(s"simplifying stream: $stm")
    time("simplifying stream") {
      simplifyUntilFixpoint(
        partialEvalStmBuild(stm.tchk().asInstanceOf[StmBuild])(facts),
        i = 0,
        skipConst = skipConst
      )(facts)
    }
  }

  @tailrec
  private def simplifyUntilFixpoint(
      s: StmBuild,
      i: Int,
      skipConst: Boolean
  )(facts: FactSet): StmBuild = {
    val simplified = time(s"iteration $i stream simplification") {
      val s1 = time("removing unused accumulators") {
        StmAccRemovalPass.removeUnusedVars(s).tchk().asInstanceOf[StmBuild]
      }
      val s2 = if (skipConst) {
        s1
      } else {
        time("removing constant accumulators") {
          StmAccRemovalPass
            .removeConstantAccumulators(s1)
            .tchk()
            .asInstanceOf[StmBuild]
        }
      }
      val s3 = time("deduplicating accumulators") {
        StmAccRemovalPass.deduplicateVars(s2).tchk().asInstanceOf[StmBuild]
      }
      val s4 = time("shrinking counters") {
        shrinkCounters(s3).tchk().asInstanceOf[StmBuild]
      }
      val s5 = time("partially evaluating stream") {
        partialEvalStmBuild(s4)(facts)
      }
      s5
    }
    val done =
      time("checking whether stream simplification has reached fixpoint") {
        simplified == s
      }
    if (done) {
      logger.trace(s"stream has reached fixpoint after ${i + 1} iterations")
      simplified
    } else {
      logger.trace(
        s"stream has not reached fixpoint yet after ${i + 1} iterations. Continuing simplification"
      )
      // New partial evaluation opportunities may have been revealed by
      // inlining constant-valued accumulator elements
      simplifyUntilFixpoint(simplified, i = i + 1, skipConst = skipConst)(facts)
    }
  }

  private def shrinkCounters(s: StmBuild): StmBuild = {
    s.accumulators
      .filter({ case (x, _) => x.typ.isInstanceOf[TyAnyInt] })
      .foldLeft(s)({
        case (
              acc,
              (
                x,
                (
                  IntCst(0),
                  Mux(Equal(x0, IntCst(lim)), IntCst(0), Sum(IntCst(1), x1)),
                  delay
                )
              )
            ) if x0 == x1 =>
          val oldTyp = x.typ.asInstanceOf[TyAnyInt]
          val newTyp = TyAnyInt.tightest(0, lim).asInstanceOf[TyUInt]
          val canShrink = newTyp.w > 0 && (
            newTyp.maxInt < oldTyp.maxInt && newTyp.minInt >= oldTyp.minInt
              || newTyp.maxInt <= oldTyp.maxInt && newTyp.minInt > oldTyp.minInt
          )
          if (!canShrink) {
            acc
          } else {
            val newX = Param(x.prefix)(newTyp)
            val newAccumulator = (
              C(0)(newTyp),
              Mux(
                newX equ C(lim)(newTyp),
                C(0)(newTyp),
                Sum(newX, C(1)(newTyp))()
              )(),
              delay
            )
            val subs =
              Map[Expr, Expr](x -> ReshapeData(newX, oldTyp)().tchk().lower)
            StmBuild(
              s.n,
              s.delay,
              s.initData,
              s.nextData.subPreserveType(subs),
              s.valid.subPreserveType(subs),
              s.accumulators
                .filter({ case (y, _) => y != x })
                .map({ case (y, (z, next, delay)) =>
                  y -> (z, next.subPreserveType(subs), delay)
                })
                .+(newX -> newAccumulator),
              s.producers.map({ case (y, (stm, ready, delay)) =>
                y -> (stm, ready.subPreserveType(subs), delay)
              })
              // Watch out: the sink annotation might contain y.
            )(annotations = s.annotations.map(_.map(_.subPreserveType(subs))))
              .tchk()
              .asInstanceOf[StmBuild]
          }
        case (acc, _) => acc
      })
  }
}

object DisabledStmBuildSimplifier extends StmBuildSimplifier {
  override def enabled: Boolean = false

  override def simplify(
      stm: StmBuild,
      skipConst: Boolean = false
  )(facts: FactSet): StmBuild = {
    partialEvalStmBuild(stm)(facts)
  }
}

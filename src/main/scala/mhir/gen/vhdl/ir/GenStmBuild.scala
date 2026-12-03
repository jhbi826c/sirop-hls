package mhir.gen.vhdl.ir

import mhir.ir._

import scala.collection.immutable.ListMap

/** A variant of [[mhir.ir.StmBuild]] that's more suitable for VHDL generation.
  *
  * @param data
  *   the `data` output expression.
  * @param valid
  *   the `valid` output expression.
  * @param producers
  *   the producer streams that feed into this component. Each producer has a
  *   name, the stream itself, and a `ready` expression.
  * @param intermediates
  *   intermediate signals defined in this component. Each one has a name and an
  *   expression that calculates the value of the intermediate using the
  *   accumulators, producers, and other intermediates in this component.
  */
case class GenStmBuild(
    data: Expr,
    valid: Expr,
    intermediates: ListMap[Param, Intermediate],
    // TODO: Define some kind of ProducerIntermediate and then get rid of this list of producers?
    producers: ListMap[Param, (Param, Expr)]
) {

  def freeVars: Set[Param] = {
    this.data.freeVars
      .++(this.valid.freeVars)
      .++(this.intermediates.values.flatMap(_.freeVars))
      .++(this.producers.flatMap({ case (_, (_, ready)) => ready.freeVars }))
      .diff(this.intermediates.keySet ++ this.producers.keySet)
  }
}

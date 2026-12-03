package mhir.gen.vhdl
package transform

import mhir.canonicalize._
import mhir.gen.vhdl.ir._
import mhir.ir._
import mhir.typecheck.TypeCheck

import scala.annotation.elidable
import scala.annotation.elidable.ASSERTION

/** This transformation adds explicit arguments in functions and function calls
  * to represent the free variables accessed by the function.
  *
  * After this transformation, no function should have any free variables.
  *
  * @note
  *   [[IntermediateInsertion]] must be run <i>before</i> this transformation,
  *   since this transformation assumes all functions have been assigned to
  *   intermediate variables. The functions may be nested; this transformation
  *   will take care of flattening them all out.
  *
  * @note
  *   this transformation assumes functions do not return other functions, so a
  *   function cannot escape the scope in which it is declared. This is
  *   reasonable because the rest of the VHDL generator makes the same
  *   assumption; after all, how would that work in hardware?
  */
object MakeFreeVarsIntoParams {

  def apply(s: GenStmBuild): GenStmBuild = {
    val s1 = EnsureTupleArgs(s)
    val s2 = FreshenAllVariables(s1)
    val functionContexts = Analysis.computeContexts(s2.intermediates, Map())
    val pass = new MakeFreeVarsIntoParams(functionContexts)
    val result = pass.apply(s2)
    assertFunctionsAreClosed(result)
    result
  }

  @elidable(ASSERTION)
  private def assertFunctionsAreClosed(s: GenStmBuild): Unit = {
    s.intermediates
      .collect({ case (x, f: FunctionIntermediate) => x -> f })
      .foreach({ case (f, i: FunctionIntermediate) =>
        val freeVars = i.freeVars
          // It's fine for one function to call another
          .filterNot(_.typ.isInstanceOf[TyArrow])
        assert(
          freeVars.isEmpty,
          s"function $f should be closed now"
            + s" (found free vars ${freeVars.map(_.name).mkString(",")})"
        )
      })
  }
}

/** Transformation that adds free variables as explicit parameters, both at the
  * function declaration and at all call sites.
  *
  * @param functionContexts
  *   for each function, which variables to add to the parameter list.
  */
private class MakeFreeVarsIntoParams(
    functionContexts: Map[Param, Seq[Param]]
) {

  def apply(s: GenStmBuild): GenStmBuild = {
    GenStmBuild(
      data = this.apply(s.data),
      valid = this.apply(s.valid),
      producers = s.producers.map({ case (x, (p, ready)) =>
        x -> (p, this.apply(ready))
      }),
      intermediates = s.intermediates.map({ case (x, i) =>
        this.apply(x, i)
      })
    )
  }

  def apply(e: Expr): Expr = {
    e match {
      case FunCall(f: Param, arg) =>
        assert(this.functionContexts.contains(f), s"unknown function: $f")
        val contextArgs = this.functionContexts(f)
        val lhs = updateLhs(f, contextArgs)
        val rhs = updateRhs(this.apply(arg), contextArgs)
        FunCall(lhs, rhs)().tchk()
      case e =>
        e.map(this.apply).tchk()
    }
  }

  def apply(x: Param, i: Intermediate): (Param, Intermediate) = {
    i match {
      case i: SequentialIntermediate => this.applyToSequentialIntermediate(x, i)
      case i: BlockIntermediate      => x -> this.applyToBlock(i)
      case i: ForGenerateIntermediate => x -> this.applyToForGenerate(i)
      case i @ (_: IpBlockInst | _: ExprAccumulator | _: VecWriteAccumulator |
          _: VecShiftLeftAccumulator) =>
        x -> i.map(this.apply)
    }
  }

  def applyToSequentialIntermediate(
      x: Param,
      i: SequentialIntermediate
  ): (Param, SequentialIntermediate) = {
    i match {
      case i: FunctionIntermediate => this.applyToFunctionIntermediate(x, i)
      case i: SimpleIntermediate   => x -> i.map(this.apply)
    }
  }

  def apply(i: Intermediate): Intermediate = {
    i match {
      case _: FunctionIntermediate =>
        // TODO: How do I know this will never happen? Do I need a type checking pass?
        // TODO: Write a proper error message
        ???
      case fgi: ForGenerateIntermediate => this.applyToForGenerate(fgi)
      case block: BlockIntermediate     => this.applyToBlock(block)
      case i @ (_: IpBlockInst | _: SimpleIntermediate | _: ExprAccumulator |
          _: VecWriteAccumulator | _: VecShiftLeftAccumulator) =>
        i.map(this.apply)
    }
  }

  private def applyToBlock(block: BlockIntermediate): BlockIntermediate = {
    val innerFunctionContexts =
      Analysis.computeContexts(block.locals, this.functionContexts)
    val innerPass = new MakeFreeVarsIntoParams(innerFunctionContexts)
    val newLocals = block.locals.map({ case (x, i) => innerPass.apply(x, i) })
    val newBody = innerPass.apply(block.body)
    BlockIntermediate(newLocals, newBody)
  }

  private def applyToForGenerate(
      i: ForGenerateIntermediate
  ): ForGenerateIntermediate = {
    ForGenerateIntermediate(
      i.loopVars,
      i.loopBoundsInclusive,
      this.apply(i.body)
    )
  }

  def applyToFunctionIntermediate(
      f: Param,
      i: FunctionIntermediate
  ): (Param, FunctionIntermediate) = {
    val FunctionIntermediate(params, intermediates, body) = i
    val outerContextArgs = functionContexts(f)
    val newF = updateLhs(f, outerContextArgs)

    val innerFunctionContexts =
      Analysis.computeContexts(intermediates, this.functionContexts)
    val innerPass = new MakeFreeVarsIntoParams(innerFunctionContexts)

    // Watch out for cases like
    //     f = (x) => 1 + g(x)
    //     g = (y) => x + y    // <-- g refers to variable x from outer scope!
    // We don't want to transform f into
    //     f = (x, x) => 1 + g(x, x)
    // since duplicate parameter names are not allowed.
    // Instead, we want something like
    //     f = (x2, x) => 1 + g(x2, x)
    val shadowedParams = outerContextArgs.intersect(params)
    val (renamedParams, renamedBody) = {
      val renamings = shadowedParams.map(x => x -> x.freshCopy).toMap
      val newParams = params.map(x => renamings.getOrElse(x, x))
      val newBody = body.subPreserveType(renamings.toMap[Expr, Expr])
      (newParams, newBody)
    }
    newF -> FunctionIntermediate(
      renamedParams ++ outerContextArgs,
      intermediates.map({ case (x, i) =>
        innerPass.applyToSequentialIntermediate(x, i)
      }),
      innerPass.apply(renamedBody)
    )
  }

  private def updateLhs(f: Param, contextArgs: Seq[Param]): Param = {
    val TyArrow(TyTuple(inTypes @ _*), outTyp) = f.typ
    val newTyp = TyArrow(TyTuple(inTypes ++ contextArgs.map(_.typ): _*), outTyp)
    Param(f.prefix, f.id)(newTyp)
  }

  private def updateRhs(explicitArg: Expr, contextArgs: Seq[Param]): Expr = {
    val Tuple(explicitArgs @ _*) = explicitArg
    Tuple(explicitArgs ++ contextArgs: _*)().tchk()
  }
}

/** Analysis to find which free variables will need to be added to each
  * function's parameter list.
  */
private object Analysis {

  def computeContexts(
      intermediates: Map[Param, Intermediate],
      outerContext: Map[Param, Seq[Param]]
  ): Map[Param, Seq[Param]] = {
    val callGraph = DiGraph(
      nodes = intermediates
        .collect({ case (x, _: FunctionIntermediate) => x })
        .toSet
        .++(outerContext.keySet),
      edges = intermediates
        .collect({ case (x, i: FunctionIntermediate) =>
          val callees = i.freeVars.filter(_.typ.isInstanceOf[TyArrow])
          callees.map(x -> _)
        })
        .flatten
        .toSet
    )
    // TODO: Produce nicer error message in case there's a cycle in the call graph?
    callGraph
      // Process callees before caller
      .topologicalOrder()
      // Map each function name to the variables it implicitly accesses
      .foldLeft(outerContext)({ case (ctx, f) =>
        intermediates.get(f) match {
          case None => ctx
          case Some(i) =>
            val contextParams = i.freeVars
              .flatMap({ g =>
                g.typ match {
                  case _: TyArrow =>
                    // f calls another function g, so whatever variables g accesses
                    // implicitly are also accessed implicitly by f
                    ctx(g)
                  case _ =>
                    // Just a normal variable
                    Seq(g)
                }
              })
            ctx + (f -> contextParams.toSeq)
        }
      })
      .mapValues(_.sortBy(x => (x.prefix, x.id)))
  }
}

private object FreshenAllVariables {

  def apply(s: GenStmBuild): GenStmBuild = {
    val renamings = s.intermediates.map({ case (x, _) => x -> x.freshCopy })
    GenStmBuild(
      data = this.applyToExpr(s.data, renamings),
      valid = this.applyToExpr(s.valid, renamings),
      intermediates = s.intermediates.map({ case (x, i) =>
        renamings(x) -> this.applyToIntermediate(i, renamings)
      }),
      producers = s.producers.map({ case (x, (p, ready)) =>
        // Don't rename the producers.
        //  (1) p refers to a stream coming from the top-level component, so renaming it would
        //      break the program.
        //  (2) There's no need for it: the rest of the program should be accessing producer data
        //      only via StmDataIntermediates, and those will be renamed.
        x -> (p, this.applyToExpr(ready, renamings))
      })
    )
  }

  private def applyToSequentialIntermediate(
      i: SequentialIntermediate,
      renamings: Map[Param, Param]
  ): SequentialIntermediate = {
    i match {
      case FunctionIntermediate(params, locals, output) =>
        val paramRenamings = params.map(x => x -> x.freshCopy).toMap
        val localRenamings = locals.map({ case (x, _) => x -> x.freshCopy })
        val innerRenamings = renamings ++ paramRenamings ++ localRenamings
        FunctionIntermediate(
          params = params.map(paramRenamings),
          locals = locals.map({ case (x, i) =>
            val newX = localRenamings(x)
            val newI = this.applyToSequentialIntermediate(i, innerRenamings)
            newX -> newI
          }),
          output = this.applyToExpr(output, innerRenamings)
        )
      case i: SimpleIntermediate => i.map(this.applyToExpr(_, renamings))
    }
  }

  private def applyToIntermediate(
      i: Intermediate,
      renamings: Map[Param, Param]
  ): Intermediate = {
    i match {
      case i: SequentialIntermediate =>
        this.applyToSequentialIntermediate(i, renamings)
      case ForGenerateIntermediate(loopVars, loopBoundsInclusive, body) =>
        val innerRenamings = renamings ++
          loopVars.map(x => x -> x.freshCopy).toMap
        ForGenerateIntermediate(
          loopVars = loopVars.map(innerRenamings(_)),
          loopBoundsInclusive = loopBoundsInclusive,
          body = this.applyToIntermediate(body, innerRenamings)
        )
      case BlockIntermediate(locals, body) =>
        val innerRenamings = renamings ++
          locals.map({ case (x, _) => x -> x.freshCopy })
        BlockIntermediate(
          locals = locals.map({ case (x, i) =>
            val newX = innerRenamings(x)
            val newI = this.applyToIntermediate(i, innerRenamings)
            newX -> newI
          }),
          body = this.applyToIntermediate(body, innerRenamings)
        )
      case i @ (_: IpBlockInst | _: SimpleIntermediate | _: Accumulator) =>
        i.map(this.applyToExpr(_, renamings))
    }
  }

  private def applyToExpr(e: Expr, renamings: Map[Param, Param]): Expr = {
    assert(
      !e.contains(classOf[Function]),
      // IntermediateInsertion should have run already, which should have gotten rid of functions
      s"expression still contains functions, which may later cause problems with shadowing: $e"
    )
    e.subPreserveType(renamings.toMap[Expr, Expr])
  }
}

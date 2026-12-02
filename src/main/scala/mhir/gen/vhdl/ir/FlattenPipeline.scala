package mhir.gen.vhdl
package ir

import mhir.canonicalize._
import mhir.gen.CodegenError
import mhir.ir._
import mhir.matchers.ShiftLeft
import mhir.optimize._
import mhir.sugar.{ExprLowering, VecCst, VecDrop, VecDropRight, VecShiftLeft}
import mhir.typecheck._

import scala.collection.immutable.ListMap

object FlattenPipeline {

  private[vhdl] def apply(
      f: Expr,
      options: VhdlGeneratorOptions
  ): FlatPipeline = {
    validateExpr(f, options)
    val (inputs, stm) = {
      val (inputs, stm1) = TypeChecker.unwrapTopLevelFunction(f)
      val stm2 = makeDataRegisterExplicitInSbuild(stm1)
      val stm3 = splitTuples(stm2)
      val stm4 = if (options.absorbOutReg) {
        absorbOutReg(stm3)
      } else {
        stm3
      }
      (inputs, stm4)
    }
    val unusedInputs = inputs.toSet.diff(stm.freeVars)
    val (sink1, nodes1) = makePipeline(stm)
    val (sink2, nodes2) = deduplicateVars(sink1, nodes1)
    val pipe1 = FlatPipeline(
      entityName = options.topName,
      sbuilds = nodes2
        .collect({ case n: StmBuildNode => n })
        .zipWithIndex
        .map({ case (node, i) => node.copy(entityName = s"sbuild_${i + 1}") }),
      lets = nodes2
        .collect({ case n: LetStmNode => n })
        .zipWithIndex
        .map({ case (node, i) => node.copy(entityName = s"letstm_${i + 1}") }),
      inputs = inputs.toSet,
      unusedInputs = unusedInputs,
      sink = sink2
    )
    val pipe2 = if (options.handshake) {
      // TODO: isn't this just due to the VHDL testbench being needlessly
      //       fragile in assuming there will always be a delay of at least 1
      //       cycle? If I fix the testbench generator, maybe I can delete
      //       this transformation.
      ensureAtLeastOneBuffer(pipe1)
    } else {
      pipe1
    }
    val pipe3 = cleanUpSbuilds(pipe2)
    pipe3
  }

  private def validateExpr(e: Expr, options: VhdlGeneratorOptions): Unit = {
    require(
      e.typ != Missing,
      "Expression must be type checked before hardware generation."
    )
    require(
      !e.hasSyntaxSugar,
      "Expression must be lowered before hardware generation."
    )
    require(
      e.freeVars.isEmpty,
      s"Cannot generate hardware for expression with free variables (${e.freeVars})."
    )
    val (inputs, stm) = e match {
      case f: Function => TypeChecker.unwrapTopLevelFunction(f)
      case e           => (Seq(), e)
    }
    for (x <- inputs) {
      require(
        x.typ.isInstanceOf[TyStm],
        s"Top-level parameter has type ${x.typ}."
          + " All top-level parameters must be streams."
      )
      val numOccurrences = stm.countFreeOccurrences(x)
      require(
        numOccurrences <= 1,
        s"Top-level parameter $x is used $numOccurrences times."
          + " No top-level parameter should be used more than once."
          + " To describe a stream with multiple consumers, consider using LetStm."
      )
      if (options.reservedKeywords.contains(x.name)) {
        throw CodegenError(
          s"'${x.name}' cannot be used as an input stream name, since it is a reserved keyword in VHDL"
        )
      }
    }
    options.outName match {
      case None => ()
      case Some(outName) =>
        if (options.reservedKeywords.contains(outName)) {
          throw CodegenError(
            s"'$outName' cannot be used as an output stream name, since it is a reserved keyword in VHDL"
          )
        }
    }
    if (options.reservedKeywords.contains(options.topName.toLowerCase)) {
      throw CodegenError(
        s"cannot generate entity '${options.topName}', since its name is a reserved keyword in VHDL"
      )
    }
  }

  private def makePipeline(e: Expr): (Param, Seq[PipelineNode]) = {
    e match {
      case x: Param =>
        (x, Seq())
      case s: StmBuild =>
        var newIntermediates = ListMap[Param, Accumulator]()
        var newProducers = ListMap[Param, (Param, Expr)]()
        var newNodes = Seq[PipelineNode]()
        for ((x, (stm, ready, _)) <- s.producers) {
          val (sink, nodes) = makePipeline(stm)
          newNodes ++= nodes
          newProducers += x -> (sink, ready)
        }
        for ((x, (init, next, _)) <- s.accumulators) {
          val acc = ExprAccumulator(
            init match {
              case _: Undefined => None
              case init         => Some(ExprIntermediate(init))
            },
            ExprIntermediate(next)
          )
          newIntermediates += (x -> acc)
        }
        val genSbuild = GenStmBuild(
          data = s.nextData,
          valid = s.valid,
          producers = newProducers,
          intermediates = newIntermediates
        )
        val x = Param("s")(s.typ)
        (x, newNodes :+ StmBuildNode("", x, genSbuild))
      case LetStm(bufSizeExpr, x, in, out) =>
        val (sinkIn, nodesIn) = makePipeline(in)
        val (sinkOut, nodesOut) = makePipeline(out)
        val IntCst(bufSize) = mhir.eval.eval(bufSizeExpr)
        val newNode = LetStmNode("", sinkIn, bufSize.toInt, Set(x))
        (sinkOut, nodesIn ++ (newNode +: nodesOut))
      case _ =>
        throw new IllegalArgumentException(
          s"cannot convert non-streaming expression to ANF: $e"
        )
    }
  }

  /** Make separate copies of the output variables in [[LetStmNode]], such that
    * each one is used only once.
    *
    * After the initial pipeline construction, you might end up with a pipeline
    * like
    * {{{
    *   Seq(
    *     LetStmNode(..., out = Set(x)),
    *     StmBuildNode(s = StmMap(x, ...), out = y),
    *     StmBuildNode(s = StmZip(x, y), ...)
    *   )
    * }}}
    * (of course, `StmMap` and `StmZip` would actually be lowered to `sbuild`).
    * Notice how the output `x` from the [[LetStmNode]] is used in two separate
    * places. We need to replace the pipeline above with something more like
    * this:
    * {{{
    *   Seq(
    *     LetStmNode(..., out = Set(x_1, x_2)),
    *     StmBuildNode(s = StmMap(x_1, ...), out = y),
    *     StmBuildNode(s = StmZip(x_2, y), ...)
    *   )
    * }}}
    */
  private def deduplicateVars(
      sink: Param,
      nodes: Seq[PipelineNode]
  ): (Param, Seq[PipelineNode]) = {
    def deduplicateVars(
        nodes: Seq[PipelineNode],
        varsToRename: Set[Param]
    ): (Map[Param, Set[Param]], Param, Seq[PipelineNode]) = {
      nodes match {
        case Seq() =>
          if (varsToRename.contains(sink)) {
            val newSink = sink.freshCopy
            (Map(sink -> Set(newSink)), newSink, Seq())
          } else {
            (Map(), sink, Seq())
          }
        case Seq(StmBuildNode(name, x, s), rest @ _*) =>
          var (renamings, newSink, newRest) =
            deduplicateVars(rest, varsToRename)
          var newProducers = ListMap[Param, (Param, Expr)]()
          for (eqn <- s.producers) {
            eqn match {
              case (x, (p: Param, ready))
                  if x.typ.isInstanceOf[TyStm] && varsToRename.contains(p) =>
                val newP = p.freshCopy
                renamings = renamings +
                  (p -> (renamings.getOrElse(p, Set()) + newP))
                newProducers += x -> (newP, ready)
              case eqn =>
                newProducers += eqn
            }
          }
          val newSbuild = GenStmBuild(
            data = s.data,
            valid = s.valid,
            producers = newProducers,
            intermediates = s.intermediates
          )
          val newNode = StmBuildNode(name, x, newSbuild)
          (renamings, newSink, newNode +: newRest)
        case Seq(LetStmNode(name, in, bufSize, out), rest @ _*) =>
          val (renamings, newSink, newRest) =
            deduplicateVars(rest, varsToRename ++ out)
          val newOut = out.flatMap(x => renamings.getOrElse(x, Set()))
          val (newRenamings, newNode) = if (varsToRename.contains(in)) {
            val newIn = in.freshCopy
            (
              renamings + (in -> (renamings.getOrElse(in, Set()) + newIn)),
              LetStmNode(name, newIn, bufSize, newOut)
            )
          } else {
            (renamings, LetStmNode(name, in, bufSize, newOut))
          }
          // The variable inside `out` is no longer needed in the renamings
          // set; it shouldn't appear in any of the nodes that may have come
          // before this one
          (newRenamings -- out, newSink, newNode +: newRest)
      }
    }
    val (renamings, newSink, newNodes) = deduplicateVars(nodes, Set())
    assert(renamings.isEmpty)
    (newSink, newNodes)
  }

  private def cleanUpSbuilds(pipe: FlatPipeline): FlatPipeline = {
    FlatPipeline(
      entityName = pipe.entityName,
      sbuilds = pipe.sbuilds.map({ case StmBuildNode(name, out, s) =>
        StmBuildNode(name, out, cleanUpSbuild(s))
      }),
      lets = pipe.lets,
      inputs = pipe.inputs,
      unusedInputs = pipe.unusedInputs,
      sink = pipe.sink
    )
  }

  /** Apply a few final transformations on the new representation of sbuild.
    */
  private def cleanUpSbuild(s: GenStmBuild): GenStmBuild = {
    renameLocalProducers(s)
  }

  private def makeDataRegisterExplicitInSbuild(e: Expr): Expr = {
    e.map(makeDataRegisterExplicitInSbuild).tchk() match {
      case s: StmBuild =>
        assert(s.nextData.hasType, "next data expression should have a type")
        val newData = Param("data")(s.nextData.typ)
        val newAccumulator =
          newData -> (s.initData, s.nextData, Tuple()(TyTuple()))
        StmBuild(
          s.n,
          s.delay,
          Undefined(Missing),
          newData,
          s.valid,
          s.accumulators + newAccumulator,
          s.producers
        )(annotations = s.annotations).tchk()
      case e => e
    }
  }

  private def splitTuples(e: Expr): Expr = {
    e.map(splitTuples).tchk() match {
      case s: StmBuild =>
        PartialEvalPass.partialEval(TupleAccumulatorSplitter.applyOnce(s))
      case e => e
    }
  }

  private def absorbOutReg(e: Expr): Expr = {
    // TODO: make this a bit more general?
    e match {
      case stm: StmBuild =>
        stm.nextData match {
          case Tuple(x: Param, y: Param)
              if x != y && y.typ == TyBool && stm.accumulators.contains(y) =>
            val (init, next, delay) = stm.accumulators(y)
            (init, next) match {
              // TODO: generalize to any init, minIndex?
              case (False, ReductionFromVec(zShift, 0))
                  if stm.accumulators.contains(zShift) =>
                val (zInit, zNext, zDelay) = stm.accumulators(zShift)
                (zInit, zDelay) match {
                  case (VecBuild(_, Function(_, False)), zDelay)
                      if zDelay == delay =>
                    zNext match {
                      case ShiftLeft(length, vec, input)
                          if vec.forall(_ == zShift) =>
                        val TyVec(elemTyp, _) = zShift.typ
                        val newLen = C(length + 1)()
                        val newZ = Param(zShift.prefix)(TyVec(elemTyp, newLen))
                        val newZInit = VecCst(newLen, False)().tchk().lower
                        val newZNext = VecShiftLeft(newZ, input)().tchk().lower
                        val newZDelay = zDelay
                        val replacements = Map(
                          y -> next.subPreserveType(
                            zShift -> VecDropRight(newZ, C(1)())().tchk().lower
                          ),
                          zShift -> VecDrop(newZ, C(1)())().tchk().lower
                        )
                        PartialEvalPass.partialEval(
                          stm
                            .addAccumulator(newZ, newZInit, newZNext, newZDelay)
                            .replaceVars(replacements)
                        )
                      case _ => e
                    }
                }
              case _ => e
            }
          case _ => e
        }
      case e => e
    }
  }

  /** Rename all the producer variables to match the corresponding stream.
    *
    * Within `sbuild` there are a bunch of producers, each of which have (1) a
    * stream `p` and (2) a variable `x` that is used within the `sbuild` to
    * refer to that stream. At this point in the compilation, `p` must be a
    * variable. Therefore, we can rename `x` to use the same name as `p`. I
    * think this makes the generated VHDL a little more readable, since we
    * aren't using multiple names to refer to the same thing.
    */
  private def renameLocalProducers(s: GenStmBuild): GenStmBuild = {
    val renamings = s.producers
      .filter({ case (x, (p, _)) => x != p })
      .map({ case (x, (p, _)) => x -> p })
    val subs = renamings.toMap[Expr, Expr]
    GenStmBuild(
      data = s.data.subPreserveType(subs),
      valid = s.valid.subPreserveType(subs),
      producers = s.producers.map({ case (x, (p, ready)) =>
        assert(x == p || renamings(x) == p)
        // The ready expressions cannot use sdata, so no need to do any
        // substitutions there
        p -> (p, ready)
      }),
      intermediates = s.intermediates.map({ case (x, i) =>
        x -> i.substitute(subs)
      })
    )
  }

  private def ensureAtLeastOneBuffer(pipe: FlatPipeline): FlatPipeline = {
    if (pipe.inputs.contains(pipe.sink)) {
      val newSink = Param("s")(pipe.sink.typ)
      val TyStm(elemTyp, _) = pipe.sink.typ
      val data = Param("data")(elemTyp)
      val nop = GenStmBuild(
        data = data,
        valid = True,
        producers = ListMap(pipe.sink -> (pipe.sink, True)),
        intermediates = ListMap(
          data -> ExprAccumulator(None, StmDataIntermediate(pipe.sink))
        )
      )
      val newNode =
        StmBuildNode(s"sbuild_${pipe.sbuilds.length + 1}", newSink, nop)
      pipe.copy(sbuilds = pipe.sbuilds :+ newNode, sink = newSink)
    } else {
      pipe
    }
  }
}

private object ReductionFromVec {

  def unapply(next: Expr): Option[(Param, Long)] = {
    next match {
      case VecAccess(x: Param, IntCst(i)) => Some((x, i))
      case Not(ReductionFromVec(x, i))    => Some(x, i)
      case And(ReductionFromVec(x1, i1), ReductionFromVec(x2, i2))
          if x1 == x2 =>
        Some((x1, math.min(i1, i2)))
      case Or(ReductionFromVec(x1, i1), ReductionFromVec(x2, i2)) if x1 == x2 =>
        Some((x1, math.min(i1, i2)))
      case _ => None
    }
  }
}

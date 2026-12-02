package mhir.gen.vhdl
package transform

import mhir.canonicalize._
import mhir.gen.vhdl.agilex7.AgilexMadd
import mhir.gen.vhdl.ir._
import mhir.ir._
import mhir.typecheck._
import org.scalatest.funsuite.AnyFunSuite

import scala.collection.immutable.ListMap

class MakeFreeVarsIntoParamsTests extends AnyFunSuite {

  test("OneFunction") {
    val p = Param("p")(TyStm(U8, 16))
    val original = {
      val x = Param("x")(U8)
      val y = Param("y")(U8)
      val z = Param("z")(TyBool)
      val w = Param("w")(U8)
      val prod = Param("prod")(U8)
      val data = Param("data")(TyTuple(TyTuple(U8, TyBool), U8, U8, U8))
      // Notice how f accesses the variables y and z, which are not parameters
      val fBody = /* x => */ Tuple(Sum(x, y)(), z)().tchk()
      val f = Param("f")(x.typ ->: fBody.typ)
      GenStmBuild(
        data = data,
        valid = FunCall(f, C(0)(U8))().__1.tchk(),
        intermediates = ListMap(
          y -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U8))),
            ExprIntermediate(Sum(C(1)(U8), y)())
          ),
          z -> ExprAccumulator(
            Some(ExprIntermediate(True)),
            ExprIntermediate(Not(z)().tchk())
          ),
          w -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U8))),
            ExprIntermediate(FunCall(f, y)().tchk())
          ),
          f -> FunctionIntermediate(Seq(x), ListMap(), fBody),
          prod -> ForGenerateIntermediate(
            AgilexMadd(
              FunCall(f, w)().__0.tchk(),
              FunCall(f, C(3)(U8))().__0.tchk(),
              C(0)(U8),
              C(0)(U8),
              chainin = C(0)(U0),
              pipeline = 0
            )
          ),
          data -> ExprIntermediate(
            Tuple(FunCall(f, C(42)(U8))(), StmData(p)(), w, prod)().tchk()
          )
        ),
        producers = ListMap(
          p -> (p, FunCall(f, C(0)(U8))().__1.tchk())
        )
      )
    }

    val actual = MakeFreeVarsIntoParams(original)

    val expected = {
      val x = Param("x")(U8)
      val y = Param("y")(U8)
      val z = Param("z")(TyBool)
      val w = Param("w")(U8)
      val prod = Param("prod")(U8)
      val data = Param("data")(TyTuple(TyTuple(U8, TyBool), U8, U8, U8))
      val f2Body = /* x => */ Tuple(Sum(x, y)(), z)().tchk()
      val f2 = Param("f")(TyTuple(x.typ, y.typ, z.typ) ->: f2Body.typ)
      GenStmBuild(
        data = data,
        valid = FunCall(f2, Tuple(C(0)(U8), y, z)())().__1.tchk(),
        intermediates = ListMap(
          y -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U8))),
            ExprIntermediate(Sum(C(1)(U8), y)())
          ),
          z -> ExprAccumulator(
            Some(ExprIntermediate(True)),
            ExprIntermediate(Not(z)().tchk())
          ),
          w -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U8))),
            ExprIntermediate(FunCall(f2, Tuple(y, y, z)())().tchk())
          ),
          f2 -> FunctionIntermediate(Seq(x, y, z), ListMap(), f2Body),
          prod -> ForGenerateIntermediate(
            AgilexMadd(
              FunCall(f2, Tuple(w, y, z)())().__0.tchk(),
              FunCall(f2, Tuple(C(3)(U8), y, z)())().__0.tchk(),
              C(0)(U8),
              C(0)(U8),
              chainin = C(0)(U0),
              pipeline = 0
            )
          ),
          data -> ExprIntermediate(
            Tuple(
              FunCall(f2, Tuple(C(42)(U8), y, z)())(),
              StmData(p)(),
              w,
              prod
            )()
              .tchk()
          )
        ),
        producers = ListMap(
          p -> (p, FunCall(f2, Tuple(C(0)(U8), y, z)())().__1.tchk())
        )
      )
    }
    assert(AlphaEquals.sbuild(actual, expected))
  }

  test("TwoFunctions") {
    val original = {
      val x = Param("x")(U16)
      val a = Param("a")(U16)
      val b = Param("b")(U16)
      val c = Param("c")(U16)
      val d = Param("d")(U16)
      val fBody = /* x => */ Sum(d, Sum(x, a)())().tchk()
      val f = Param("f")(U16 ->: fBody.typ)
      val gBody = /* a => */ Sum(FunCall(f, a)(), b, d)().tchk()
      val g = Param("g")(U16 ->: gBody.typ)
      val hBody = /* x => */ Prod(FunCall(g, x)(), FunCall(f, c)())().tchk()
      val h = Param("h")(U16 ->: hBody.typ)
      val kBody = /* x => */ Prod(x, x)().tchk()
      val k = Param("k")(U16 ->: kBody.typ)
      GenStmBuild(
        data = FunCall(k, FunCall(h, C(42)(U16))())().tchk(),
        valid = True,
        intermediates = ListMap(
          a -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U16))),
            ExprIntermediate(Sum(C(1)(U16), a)().tchk())
          ),
          b -> ExprAccumulator(
            Some(ExprIntermediate(C(42)(U16))),
            ExprIntermediate(WrappingDiff(a, C(1)(U16))().tchk())
          ),
          c -> ExprAccumulator(
            Some(ExprIntermediate(C(1)(U16))),
            ExprIntermediate(Sum(C(1)(U16), a)().tchk())
          ),
          d -> ExprAccumulator(
            Some(ExprIntermediate(C(9)(U16))),
            ExprIntermediate(Sum(C(1)(U16), d)().tchk())
          ),
          f -> FunctionIntermediate(Seq(x), ListMap(), fBody),
          g -> FunctionIntermediate(Seq(a), ListMap(), gBody),
          h -> FunctionIntermediate(Seq(x), ListMap(), hBody),
          k -> FunctionIntermediate(Seq(x), ListMap(), kBody)
        ),
        producers = ListMap()
      )
    }
    val actual = MakeFreeVarsIntoParams(original)

    val expected = {
      val x = Param("x")(U16)
      val a = Param("a")(U16)
      val a2 = Param("a2")(U16)
      val b = Param("b")(U16)
      val c = Param("c")(U16)
      val d = Param("d")(U16)
      val f2Body = /* (x, a, d) => */ Sum(d, Sum(x, a)())().tchk()
      val f2 = Param("f2")((U16, U16, U16) ->: f2Body.typ)
      val g2Body = /* (a2, a, b, d) => */ Sum(
        FunCall(f2, Tuple(a2, a, d)())(),
        b,
        d
      )().tchk()
      val g2 = Param("g2")(TyTuple(U16, U16, U16, U16) ->: g2Body.typ)
      val h2Body = /* (x, a, b, c, d) => */ Prod(
        FunCall(g2, Tuple(x, a, b, d)())(),
        FunCall(f2, Tuple(c, a, d)())()
      )().tchk()
      val h2 = Param("h2")(TyTuple(U16, U16, U16, U16, U16) ->: h2Body.typ)
      val k2Body = /* x => */ Prod(x, x)().tchk()
      val k2 = Param("k2")(TyTuple(U16) ->: k2Body.typ)
      GenStmBuild(
        data = FunCall(
          k2,
          Tuple(FunCall(h2, Tuple(C(42)(U16), a, b, c, d)())())()
        )().tchk(),
        valid = True,
        intermediates = ListMap(
          a -> ExprAccumulator(
            Some(ExprIntermediate(C(0)(U16))),
            ExprIntermediate(Sum(C(1)(U16), a)().tchk())
          ),
          b -> ExprAccumulator(
            Some(ExprIntermediate(C(42)(U16))),
            ExprIntermediate(WrappingDiff(a, C(1)(U16))().tchk())
          ),
          c -> ExprAccumulator(
            Some(ExprIntermediate(C(1)(U16))),
            ExprIntermediate(Sum(C(1)(U16), a)().tchk())
          ),
          d -> ExprAccumulator(
            Some(ExprIntermediate(C(9)(U16))),
            ExprIntermediate(Sum(C(1)(U16), d)().tchk())
          ),
          f2 -> FunctionIntermediate(Seq(x, a, d), ListMap(), f2Body),
          g2 -> FunctionIntermediate(Seq(a2, a, b, d), ListMap(), g2Body),
          h2 -> FunctionIntermediate(Seq(x, a, b, c, d), ListMap(), h2Body),
          k2 -> FunctionIntermediate(Seq(x), ListMap(), k2Body)
        ),
        producers = ListMap()
      )
    }
    assert(AlphaEquals.sbuild(actual, expected))
  }

  test("FunctionInsideForGenerate") {
    val n = 4
    val original = {
      val v = Param("v")(TyVec(U8, n))
      val i = Param("i")(U8)
      val k = Param("k")(U8)
      val f = Param("f")(U8 ->: U8)
      val x = Param("x")(U8)
      GenStmBuild(
        data = v,
        valid = True,
        intermediates = ListMap(
          k -> ExprIntermediate(C(42)(U8)),
          v -> ForGenerateIntermediate(
            Seq(i),
            Seq(n - 1),
            BlockIntermediate(
              locals = ListMap(
                f -> FunctionIntermediate(
                  params = Seq(x),
                  locals = ListMap(),
                  output = Sum(x, k)().tchk()
                )
              ),
              body = ExprIntermediate(FunCall(f, i)().tchk())
            )
          )
        ),
        producers = ListMap()
      )
    }

    val actual = MakeFreeVarsIntoParams.apply(original)

    val expected = {
      val v = Param("v")(TyVec(U8, n))
      val i = Param("i")(U8)
      val k = Param("k")(U8)
      val f = Param("f")((U8, U8) ->: U8)
      val x = Param("x")(U8)
      GenStmBuild(
        data = v,
        valid = True,
        intermediates = ListMap(
          k -> ExprIntermediate(C(42)(U8)),
          v -> ForGenerateIntermediate(
            Seq(i),
            Seq(n - 1),
            BlockIntermediate(
              locals = ListMap(
                f -> FunctionIntermediate(
                  params = Seq(x, k),
                  locals = ListMap(),
                  output = Sum(x, k)().tchk()
                )
              ),
              body = ExprIntermediate(FunCall(f, Tuple(i, k)())().tchk())
            )
          )
        ),
        producers = ListMap()
      )
    }

    assert(AlphaEquals.sbuild(actual, expected))
  }

  test("NestedFunction") {
    val original = {
      val f = Param("f")(U8 ->: U8)
      val g = Param("g")(U8 ->: U8)
      GenStmBuild(
        data = FunCall(f, C(42)(U8))(),
        valid = True,
        producers = ListMap(),
        intermediates = ListMap(
          f -> {
            val x = Param("x")(U8)
            val k = Param("k")(U8)
            FunctionIntermediate(
              params = Seq(x),
              locals = ListMap(
                k -> ExprIntermediate(C(99)(U8)),
                g -> {
                  val y = Param("y")(U8)
                  FunctionIntermediate(
                    params = Seq(y),
                    locals = ListMap(),
                    output = Sum(x, y, k)().tchk()
                  )
                }
              ),
              output = FunCall(g, Div(x, C(2)(U8))())().tchk()
            )
          }
        )
      )
    }

    val actual = MakeFreeVarsIntoParams.apply(original)

    val expected = {
      val f = Param("f")(TyTuple(U8) ->: U8)
      val g = Param("g")((U8, U8, U8) ->: U8)
      GenStmBuild(
        data = FunCall(f, Tuple(C(42)(U8))())(),
        valid = True,
        producers = ListMap(),
        intermediates = ListMap(
          f -> {
            val x = Param("x")(U8)
            val k = Param("k")(U8)
            FunctionIntermediate(
              params = Seq(x),
              locals = ListMap(
                k -> ExprIntermediate(C(99)(U8)),
                g -> {
                  val y = Param("y")(U8)
                  FunctionIntermediate(
                    params = Seq(y, k, x),
                    locals = ListMap(),
                    output = Sum(x, y, k)().tchk()
                  )
                }
              ),
              output = FunCall(g, Tuple(Div(x, C(2)(U8))(), k, x)())().tchk()
            )
          }
        )
      )
    }

    assert(AlphaEquals.sbuild(actual, expected))
  }

  test("Shadowing") {
    val original = {
      val f = Param("f", -1)(U16 ->: U16)
      val a = Param("a", -1)(U16)
      val b = Param("b", -1)(U16)
      val c = Param("c", -1)(U16)
      val v = Param("v", -1)(TyVec(U16, 4))
      val g = Param("g", -1)(U16 ->: U16)
      GenStmBuild(
        data = v,
        valid = True,
        producers = ListMap(),
        intermediates = ListMap(
          a -> ExprIntermediate(C(155)(U16)),
          b -> ExprIntermediate(C(156)(U16)),
          c -> ExprIntermediate(C(157)(U16)),
          f -> { // free variables: 'a', 'b', 'c'
            val x = Param("x")(U16)
            FunctionIntermediate(
              params = Seq(x),
              locals = ListMap(),
              output = Sum(Prod(a, b)(), Prod(c, x)())().tchk()
            )
          },
          v -> ForGenerateIntermediate(
            loopVars = Seq(a), // 'a' shadowed here
            loopBoundsInclusive = Seq(3),
            body = BlockIntermediate(
              locals = ListMap(
                b -> ExprIntermediate(C(17)(U16)), // 'b' shadowed here
                g -> {
                  val y = Param("y")(U16)
                  val result = Param("result")(U16)
                  FunctionIntermediate(
                    params = Seq(y),
                    locals = ListMap(
                      c -> ExprIntermediate(C(23)(U16)), // 'c' shadowed here
                      result -> ExprIntermediate(
                        Sum(a, b, FunCall(f, c)())().tchk()
                      )
                    ),
                    output = result
                  )
                }
              ),
              body = ExprIntermediate(FunCall(g, a)().tchk())
            )
          )
        )
      )
    }

    val actual = MakeFreeVarsIntoParams.apply(original)

    val expected = {
      val f = Param("f", 7)(TyTuple(U16, U16, U16, U16) ->: U16)
      val a = Param("a", 4)(U16)
      val a2 = Param("a", 10)(U16)
      val b = Param("b", 5)(U16)
      val b2 = Param("b", 11)(U16)
      val c = Param("c", 6)(U16)
      val c2 = Param("c", 14)(U16)
      val v = Param("v", 8)(TyVec(U16, 4))
      val g = Param("g", 12)(TyTuple(U16, U16, U16, U16, U16, U16) ->: U16)
      GenStmBuild(
        data = v,
        valid = True,
        producers = ListMap(),
        intermediates = ListMap(
          a -> ExprIntermediate(C(155)(U16)),
          b -> ExprIntermediate(C(156)(U16)),
          c -> ExprIntermediate(C(157)(U16)),
          f -> { // free variables now params: 'a', 'b', 'c'
            val x = Param("x", 9)(U16)
            FunctionIntermediate(
              params = Seq(x, a, b, c),
              locals = ListMap(),
              output = Sum(Prod(a, b)(), Prod(c, x)())().tchk()
            )
          },
          v -> ForGenerateIntermediate(
            loopVars = Seq(a2), // 'a' no longer shadowed here
            loopBoundsInclusive = Seq(3),
            body = BlockIntermediate(
              locals = ListMap(
                // 'b' no longer shadowed here
                b2 -> ExprIntermediate(C(17)(U16)),
                g -> {
                  val y = Param("y", 13)(U16)
                  val result = Param("result", 15)(U16)
                  FunctionIntermediate(
                    params = Seq(y, a, a2, b, b2, c),
                    locals = ListMap(
                      // 'c' no longer shadowed here
                      c2 -> ExprIntermediate(C(23)(U16)),
                      result -> ExprIntermediate(
                        Sum(a2, b2, FunCall(f, Tuple(c2, a, b, c)())())()
                          .tchk()
                      )
                    ),
                    output = result
                  )
                }
              ),
              body = ExprIntermediate(
                FunCall(g, Tuple(a2, a, a2, b, b2, c)())().tchk()
              )
            )
          )
        )
      )
    }

    assert(AlphaEquals.sbuild(actual, expected))
  }
}

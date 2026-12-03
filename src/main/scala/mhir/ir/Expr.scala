package mhir.ir

import java.util.concurrent.atomic.AtomicLong
import scala.annotation.elidable
import scala.annotation.elidable.ASSERTION

/** A node in the IR.
  *
  * ==Important Note About [[equals]] and [[hashCode]]==
  * The [[equals]] and [[hashCode]] methods of an [[Expr]] must NOT depend on
  * arithmetic simplification via the [[lift.arithmetic]] library, even
  * indirectly. In particular, this means they must NOT use methods like
  * [[Type.~=]] which use the arithmetic expression library to compare vector
  * lengths. This restriction is due to the fact that the library may invoke
  * [[equals]] or [[hashCode]] while arithmetic simplification is temporarily
  * disabled.
  *
  * @param children
  *   all children of this node.
  * @param typ
  *   The type of this node. If this node has a type other than
  *   <code>Missing</code>, then all its children must also have types other
  *   than <code>Missing</code>.
  */
sealed abstract class Expr(val children: Expr*)(val typ: Type) {

  /** The name of this class. This is useful, for example, for including the
    * class name in an error message without hard-coding it.
    */
  def className: String = this.getClass.getSimpleName

  /** Insist that this expression has been type checked.
    *
    * @param action
    *   the action that must be preceded by type checking.
    */
  def requireType(action: String = "lowering"): Unit = {
    require(
      this.typ != Missing,
      s"$className must be type checked before $action."
    )
  }

  /** Whether this expression has a type that is not [[Missing]].
    */
  def hasType: Boolean = this.typ != Missing

  assert(
    !this.hasType || this.children.forall(_.hasType),
    s"a typed Expr must have typed children, but a child of $className has no type"
  )

  lazy val hasSyntaxSugar: Boolean = {
    this match {
      case _: SyntaxSugar => true
      case e              => e.children.exists(_.hasSyntaxSugar)
    }
  }

  /** Finds all the free variables in this expression.
    */
  lazy val freeVars: Set[Param] = {
    this match {
      case x: Param       => x.typ.freeVars + x
      case Function(x, e) => x.typ.freeVars ++ (e.freeVars - x)
      case LetStm(bufSize, x, in, out) =>
        bufSize.freeVars ++ x.typ.freeVars ++ in.freeVars ++ (out.freeVars - x)
      case stm: StmBuild =>
        (
          // Free variables in the stream length and seeds are definitely free,
          // even if they are bound by the stream
          stm.n.freeVars
            ++ stm.delay.freeVars
            ++ stm.initData.freeVars
            ++ stm.accumulators.flatMap({ case (x, (init, _, delay)) =>
              x.typ.freeVars ++ init.freeVars ++ delay.freeVars
            })
            ++ stm.producers.flatMap({ case (x, (stm, _, delay)) =>
              x.typ.freeVars ++ stm.freeVars ++ delay.freeVars
            })
            // There may be bound variables in the output and "next" functions
            ++ (
              stm.nextData.freeVars ++ stm.valid.freeVars ++
                stm.producers.flatMap({ case (_, (_, ready, _)) =>
                  ready.freeVars
                }) ++
                stm.accumulators.flatMap({ case (_, (_, next, _)) =>
                  next.freeVars
                })
            ).diff(stm.namesDefinedHere)
        )
      case e =>
        e.children.map(_.freeVars).foldLeft(e.typ.freeVars)(_ ++ _)
    }
  }

  /** Reconstruct this expression with new children or a new type annotation.
    *
    * @param typ
    *   the new type annotation.
    * @param newChildren
    *   the new children.
    * @throws mhir.ir.BadRebuildError
    *   if the new children are invalid (usually because there are too few or
    *   too many).
    */
  def rebuild(typ: Type, newChildren: Seq[Expr]): Expr

  override def toString: String = ExprPrinter.displayOneLine(this)

  /** Check whether this expression is alpha-equivalent to [[that]].
    *
    * Two expressions are alpha-equivalent if you can consistently rename bound
    * variables (e.g., function parameters) and find that they are syntactically
    * equal:
    * https://en.wikipedia.org/wiki/Lambda_calculus#:~:text=alpha%2Dequivalent
    *
    * !!!!! WARNING !!!!! This method may be extremely slow in certain cases.
    * [[mhir.ir.StmBuild.alphaEquals]] in particular has an O(n!) runtime in the
    * worst case, where `n` is the number of accumulators and producers.
    * [[alphaEquals]] should therefore usually be avoided in the main code,
    * although using it in tests is OK.
    */
  def alphaEquals(that: Expr): Boolean = {
    that match {
      case that if that.getClass != this.getClass => false
      case that: Expr =>
        val thisChildren = this.children
        val thatChildren = that.children
        thisChildren.length == thatChildren.length &&
        thisChildren
          .zip(thatChildren)
          .forall({ case (x, y) => x alphaEquals y })
    }
  }
}

/** A tuple.
  *
  * @param elems
  *   the contents of the tuple.
  */
case class Tuple(elems: Expr*)(typ: Type = Missing)
    extends Expr(elems: _*)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr =
    Tuple(newChildren: _*)(typ)
}

/** Access an element within a tuple.
  *
  * @param t
  *   the tuple to read from.
  * @param i
  *   the index to access within the tuple. The index is zero-based.
  */
case class TupleAccess(t: Expr, i: IntCst)(typ: Type = Missing)
    extends Expr(t, i)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(t, i: IntCst) => TupleAccess(t, i)(typ)
      case _                 => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** A variable.
  *
  * To ensure variables are unique and facilitate generating new variables, each
  * variable's name is constructed from a prefix together with a unique number.
  * For variables which do not really have an ID (e.g., directly after parsing),
  * just use an ID of -1.
  *
  * @param prefix
  *   the prefix for the variable name.
  * @param id
  *   the unique number for the variable name.
  */
case class Param(prefix: String, id: Long)(typ: Type) extends Expr()(typ) {
  assert(prefix.nonEmpty, "parameter prefix should not be empty")

  val name: String = if (this.id <= 0) prefix else s"${prefix}_$id"

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Param = {
    require(newChildren.isEmpty)
    Param(this.prefix, this.id)(typ)
  }

  /** Create a new variable with the same prefix as this one, but with a fresh
    * ID.
    */
  def freshCopy: Param = Param(this.prefix)(this.typ)

  override def alphaEquals(that: Expr): Boolean = {
    that match {
      case that: Param => this.name == that.name
      case _           => false
    }
  }

  override def toString: String = name
}

/** Companion object for [[Param]].
  */
case object Param {
  private val idCtr = new AtomicLong(0)

  def apply(prefix: String)(typ: Type = Missing): Param = {
    new Param(prefix, idCtr.incrementAndGet())(typ)
  }

  /** Reset the internal counter for fresh variables to its initial value.
    */
  def reset(): Unit = {
    this.idCtr.set(0)
  }
}

/** A function.
  *
  * As is common in functional programming languages, only functions of one
  * variable are supported. If you want a function of zero parameters for some
  * reason, you can take as input an empty tuple. If you want a function of more
  * than one variable, you can either take as input a tuple containing the
  * arguments or you can write a function of type `T1 -> T2 -> T3` (i.e., use
  * currying).
  *
  * @param param
  *   the function parameter.
  * @param body
  *   the body of the function.
  */
case class Function(param: Param, body: Expr)(typ: Type = Missing)
    extends Expr(param, body)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(x: Param, body: Expr) => Function(x, body)(typ)
      case _ => throw new BadRebuildError(this, newChildren)
    }
  }

  override def alphaEquals(x: Expr): Boolean = {
    x match {
      case that: Function if that.param == this.param =>
        // Skip the substitution, which may be slow
        this.body alphaEquals that.body
      case that: Function =>
        val fresh = Param("p")()
        val thisRenamed =
          this.body.subAndEraseType(
            this.param -> fresh.rebuild(this.param.typ)
          )(NoOpCanonicalizer)
        val thatRenamed =
          that.body.subAndEraseType(
            that.param -> fresh.rebuild(that.param.typ)
          )(NoOpCanonicalizer)
        thisRenamed alphaEquals thatRenamed
      case _ => false
    }
  }
}

/** A function application.
  *
  * @param f
  *   the function.
  * @param arg
  *   the argument.
  */
case class FunCall(f: Expr, arg: Expr)(typ: Type = Missing)
    extends Expr(f, arg)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    require(newChildren.length == 2)
    FunCall(newChildren.head, newChildren(1))(typ)
  }
}

/** An expression which must have type [[TyAnyInt]] if it is well-typed.
  *
  * Note that the type may temporarily be [[Missing]] rather than [[TyAnyInt]]
  * if this expression's children have not yet been type checked.
  */
sealed abstract class IntExpr(children: Expr*)(typ: Type)
    extends Expr(children: _*)(typ)

/** An integer constant.
  *
  * @param i
  *   the integer value.
  */
case class IntCst(i: Long)(typ: Type = Missing) extends IntExpr()(typ) {
  typ match {
    case Missing => ()
    case int: TyAnyInt =>
      if (!int.contains(i)) {
        throw OverflowException(i, int)
      }
    case t =>
      throw new IllegalArgumentException(
        s"Invalid type $t for integer constant."
      )
  }

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    require(typ.isInstanceOf[TyAnyInt] || typ == Missing)
    require(newChildren.isEmpty)
    IntCst(i)(typ)
  }

  override def alphaEquals(that: Expr): Boolean = {
    that match {
      case that: IntCst => this.i == that.i
      case _            => false
    }
  }
}

/** Shorthand for [[IntCst]].
  */
object C {

  /** Constructs an [[IntCst]].
    *
    * @param i
    *   the integer value.
    * @param typ
    *   the type annotation.
    */
  def apply(i: Long)(typ: Type = Missing): IntCst = {
    IntCst(i)(typ)
  }
}

/** The sum of many values.
  *
  * @note
  *   overflow is undefined behaviour.
  *
  * @param terms
  *   the expressions to add up.
  */
case class Sum(terms: Expr*)(typ: Type = Missing)
    extends IntExpr(terms: _*)(typ) {
  require(terms.length >= 2, s"$className must have at least two terms.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    Sum(newChildren: _*)(typ)
  }
}

/** Smarter factory for [[Sum]].
  */
object MaybeSum {

  /** Constructs a [[Sum]], but only if at least two terms are given.
    */
  def apply(terms: Expr*)(typ: Type = Missing): Expr = {
    terms match {
      case Seq()  => IntCst(0)(typ)
      case Seq(e) => e
      case terms  => Sum(terms: _*)(typ)
    }
  }
}

/** The product of many values.
  *
  * @note
  *   overflow is undefined behaviour.
  *
  * @param factors
  *   the expressions to multiply.
  */
case class Prod(factors: Expr*)(typ: Type = Missing)
    extends IntExpr(factors: _*)(typ) {
  require(factors.length >= 2, s"$className must have at least two factors.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    Prod(newChildren: _*)(typ)
  }
}

/** Smarter factory for [[Prod]].
  */
object MaybeProd {

  /** Constructs a [[Prod]], but only if at least two factors are given.
    */
  def apply(factors: Expr*)(typ: Type = Missing): Expr = {
    factors match {
      case Seq()   => IntCst(1)(typ)
      case Seq(e)  => e
      case factors => Prod(factors: _*)(typ)
    }
  }
}

/** Integer division, like `/` in Scala and VHDL.
  *
  * @param e1
  *   the numerator.
  * @param e2
  *   the denominator.
  */
case class Div(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    require(newChildren.length == 2)
    Div(newChildren.head, newChildren(1))(typ)
  }
}

/** The remainder after division, like Scala's `%` and VHDL's `rem`.
  *
  * @param e1
  *   the numerator.
  * @param e2
  *   the denominator.
  */
case class Mod(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    require(newChildren.length == 2)
    Mod(newChildren.head, newChildren(1))(typ)
  }
}

/** The sum of the given expressions, with overflow wrapping around as usual in
  * 2's complement.
  *
  * @param terms
  *   the expressions to add.
  */
case class WrappingSum(terms: Expr*)(typ: Type = Missing)
    extends IntExpr(terms: _*)(typ) {
  assert(terms.length >= 2, s"$className must have at least two terms.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    WrappingSum(newChildren: _*)(typ)
  }
}

/** Smarter factory for [[WrappingSum]].
  */
object MaybeWrappingSum {

  /** Constructs a [[WrappingSum]], but only if at least two terms are given.
    */
  def apply(terms: Expr*)(typ: Type = Missing): Expr = {
    terms match {
      case Seq()  => IntCst(0)(typ)
      case Seq(e) => e
      case terms  => WrappingSum(terms: _*)(typ)
    }
  }
}

/** The difference of two numbers, with overflow wrapping around as usual in 2's
  * complement.
  *
  * @param e1
  *   the first term (the minuend).
  * @param e2
  *   the second term (the subtrahend).
  */
case class WrappingDiff(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => WrappingDiff(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** The product of the given expressions, with overflow wrapping around as usual
  * in 2's complement.
  *
  * @param factors
  *   the expressions to multiply.
  */
case class WrappingProd(factors: Expr*)(typ: Type = Missing)
    extends IntExpr(factors: _*)(typ) {
  assert(factors.length >= 2, s"$className must have at least two factors.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    WrappingProd(newChildren: _*)(typ)
  }
}

/** Smarter factory for [[WrappingProd]].
  */
object MaybeWrappingProd {

  /** Constructs a [[WrappingProd]], but only if at least two factors are given.
    */
  def apply(factors: Expr*)(typ: Type = Missing): Expr = {
    factors match {
      case Seq()   => IntCst(1)(typ)
      case Seq(e)  => e
      case factors => WrappingProd(factors: _*)(typ)
    }
  }
}

/** Sign extend an integer to be [[w]] bits wide.
  *
  * @param e
  *   the integer to pad.
  * @param w
  *   the new width.
  */
case class PadTo(e: Expr, w: Int)(typ: Type = Missing) extends IntExpr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => PadTo(e, w)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }

  override def alphaEquals(that: Expr): Boolean = {
    that match {
      case that: PadTo => (this.e alphaEquals that.e) && this.w == that.w
      case _           => false
    }
  }
}

/** Truncate an integer to be [[w]] bits wide by dropping the most significant
  * bits.
  *
  * It is undefined behaviour if the value of the input does not fit within the
  * target type.
  *
  * @param e
  *   the integer to truncate.
  * @param w
  *   the new width.
  */
case class TruncateTo(e: Expr, w: Int)(typ: Type = Missing)
    extends IntExpr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => TruncateTo(e, w)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }

  override def alphaEquals(that: Expr): Boolean = {
    that match {
      case that: TruncateTo => (this.e alphaEquals that.e) && this.w == that.w
      case _                => false
    }
  }
}

/** Convert an unsigned integer to a signed integer.
  *
  * @param e
  *   the integer to convert.
  */
case class ToSigned(e: Expr)(typ: Type = Missing) extends IntExpr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => ToSigned(e)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Convert a signed integer to an unsigned integer.
  *
  * It is undefined behaviour if the value of the input is negative.
  *
  * @param e
  *   the integer to convert.
  */
case class ToUnsigned(e: Expr)(typ: Type = Missing) extends IntExpr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => ToUnsigned(e)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Convert any (data) value to a vector of booleans.
  */
case class Bits(e: Expr)(typ: Type = Missing) extends Expr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => Bits(e)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Interpret a vector of booleans as a value of the given type.
  */
case class InterpretAs(e: Expr, targetTyp: Type)(typ: Type = Missing)
    extends Expr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => InterpretAs(e, this.targetTyp)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Bitwise left shift.
  *
  * @param e1
  *   the number to shift.
  * @param e2
  *   the number of bits to shift by.
  */
case class LShift(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => LShift(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Arithmetic right shift.
  *
  * @param e1
  *   the number to shift.
  * @param e2
  *   the number of bits to shift by.
  */
case class ARShift(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => ARShift(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Logical right shift.
  *
  * @param e1
  *   the number to shift.
  * @param e2
  *   the number of bits to shift by.
  */
case class LRShift(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends IntExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => LRShift(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** A fixed-point number constant.
  *
  * @param numer
  *   the numerator of the fixed-point number. The denominator is determined by
  *   [[typ]].
  */
case class FixCst(numer: Long)(override val typ: TyFix) extends Expr()(typ) {
  if (!this.typ.t.contains(numer)) {
    throw OverflowException(numer, this.typ.t)
  }

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    if (typ != Missing && typ != this.typ) {
      throw new IllegalArgumentException(
        s"Wrong type passed to rebuild: expected ${this.typ}, got $typ"
      )
    }
    newChildren match {
      case Seq() => this
      case _     => throw new BadRebuildError(this, newChildren)
    }
  }

  override def alphaEquals(that: Expr): Boolean = {
    that match {
      case that: FixCst => this.numer == that.numer
      case _            => false
    }
  }
}

/** The product of an integer and a fixed-point number.
  *
  * @param e1
  *   the integer factor.
  * @param e2
  *   the fixed-point factor.
  */
case class IntFixProd(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends Expr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => IntFixProd(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** An expression which must have type [[TyBool]] if it is well-typed.
  *
  * Note that the type may temporarily be [[Missing]] rather than [[TyBool]] if
  * this expression's children have not yet been type checked.
  */
sealed abstract class BoolExpr(children: Expr*)(typ: Type)
    extends Expr(children: _*)(typ)

/** A boolean constant.
  */
sealed abstract class BoolCst extends BoolExpr()(TyBool) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    require(typ == TyBool || typ == Missing)
    require(newChildren.isEmpty)
    this
  }
}

/** The boolean constant "true."
  */
case object True extends BoolCst

/** The boolean constant "false."
  */
case object False extends BoolCst

/** A multiplexer.
  *
  * A multiplexer behaves similarly to and if-then-else expression, except that
  * both branches will always be evaluated. In practice, this simply means that
  * you must be careful about side effects in a [[Mux]]. If there is an error in
  * the branch that is <i>not</i> selected (e.g., an out-of-bounds vector
  * access), then that branch's value may be undefined, but it will be
  * discarded.
  *
  * @param c
  *   the condition.
  * @param t
  *   what to return if the condition evaluates to [[True]].
  * @param f
  *   what to return if the condition evaluates to [[False]].
  */
case class Mux(c: Expr, t: Expr, f: Expr)(typ: Type = Missing)
    extends Expr(c, t, f)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(c, t, f) => Mux(c, t, f)(typ)
      case _            => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Checks whether two pieces of data are equal.
  *
  * @param e1
  *   the left-hand side.
  * @param e2
  *   the right-hand side.
  */
case class Equal(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends BoolExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => Equal(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Checks whether one number is strictly less than another.
  *
  * @param e1
  *   the left-hand side.
  * @param e2
  *   the right-hand side.
  */
case class LessThan(e1: Expr, e2: Expr)(typ: Type = Missing)
    extends BoolExpr(e1, e2)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e1, e2) => LessThan(e1, e2)(typ)
      case _           => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Logical NOT.
  *
  * @param e
  *   the condition to negate.
  */
case class Not(e: Expr)(typ: Type = Missing) extends BoolExpr(e)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(e) => Not(e)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Logical AND.
  *
  * @param terms
  *   the operands.
  */
case class And(terms: Expr*)(typ: Type = Missing)
    extends BoolExpr(terms: _*)(typ) {
  require(terms.length >= 2, "And must have at least two terms.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    And(newChildren: _*)(typ)
  }

  def remove(c: Expr): Expr = {
    terms.filter(e => e != c) match {
      case Seq()  => True
      case Seq(e) => e
      case terms  => And(terms: _*)(this.typ)
    }
  }
}

/** Smarter factory for [[And]].
  */
object MaybeAnd {

  /** Constructs an [[And]], but only if at least two terms are given.
    */
  def apply(terms: Expr*)(typ: Type = Missing): Expr = {
    terms match {
      case Seq()  => True
      case Seq(e) => e
      case terms  => And(terms: _*)(typ)
    }
  }
}

/** Logical OR.
  *
  * @param terms
  *   the operands.
  */
case class Or(terms: Expr*)(typ: Type = Missing)
    extends BoolExpr(terms: _*)(typ) {
  require(terms.length >= 2, "Or must have at least two terms.")

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    Or(newChildren: _*)(typ)
  }

  def remove(c: Expr): Expr = {
    terms.filter(e => e != c) match {
      case Seq()  => False
      case Seq(e) => e
      case terms  => Or(terms: _*)(this.typ)
    }
  }
}

/** Smarter factory for [[Or]].
  */
object MaybeOr {

  /** Constructs an [[Or]], but only if at least two terms are given.
    */
  def apply(terms: Expr*)(typ: Type = Missing): Expr = {
    terms match {
      case Seq()  => False
      case Seq(e) => e
      case terms  => Or(terms: _*)(typ)
    }
  }
}

/** Represents an unknown value of the given type.
  *
  * The semantics of [[Undefined]] are similar to LLVM's "poison":
  * https://llvm.org/docs/UndefinedBehavior.html#poison-values. For example,
  * {{{2 * undefined}}} evaluates to `undefined`. This may be slightly
  * surprising for the programmer: e.g., {{{(2 * undefined) % 2}}} evaluates to
  * `undefined`, not 0. However, the Sirop compiler is allowed to transform an
  * expression that evaluates to `undefined` into one that evaluates to a
  * concrete value. Thus, it is allowed to automatically transform
  * {{{(2 * x) % 2}}} into 0, as expected.
  *
  * Having `undefined` evaluate to a random value on each read (similar to
  * LLVM's `undef`) would make transformations like {{{2 * x --> x + x}}}
  * unsound. Having `undefined` behave like LLVM's `freeze` (i.e., the value is
  * random but consistent between uses) would make it unsound to substitute
  * arguments into the body of a function unless you can prove the arguments
  * will not be `undefined`.
  */
final case class Undefined(override val typ: Type) extends Expr()(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq() => Undefined(typ)
      case _     => throw new BadRebuildError(this, newChildren)
    }
  }

  override def equals(obj: Any): Boolean = {
    // Need to override equals if you want the type to be ignored.
    // This is to be consistent with other AST nodes, which also ignore types
    // for the purpose of checking equality.
    obj match {
      case _: Undefined => true
      case _            => false
    }
  }

  override def hashCode(): Int = Undefined.hashCode()
}

object Undefined {
  def apply(typ: Type): Undefined = {
    if (!typ.isData && typ != Missing) {
      throw new IllegalArgumentException(
        s"Cannot construct undefined value for non-data type $typ."
      )
    }
    new Undefined(typ)
  }
}

/** Expression that constructs a fixed-length stream.
  *
  * Streams are collections that do <i>not</i> support random access. You can
  * only ever access the next element of a stream, and once you read the element
  * it will only be available for one time step.
  *
  * The output, accumulators, and producers all have some delay in time steps.
  * This tells you when the output data becomes valid, when the accumulator can
  * start being updated, and when the producer stream's data becomes valid. They
  * are all ignored when the handshake protocol is enabled. [[initData]] is
  * likewise ignored when the handshake protocol is enabled.
  *
  * @param n
  *   the length of the stream. This must <i>not</i> depend on any of the
  *   accumulators or producers.
  * @param delay
  *   the delay (in time steps) until the data in this stream becomes valid.
  *   This must <i>not</i> depend on any of the * accumulators or producers.
  * @param initData
  *   the contents of the `data` output register before [[delay]] is over. This
  *   must <i>not</i> depend on any of the * accumulators or producers.
  * @param nextData
  *   an expression for the next output of this stream. This may depend on any
  *   of the accumulators and producers.
  * @param valid
  *   an expression indicating whether the next output of this stream is valid.
  *   If not, then the value of [[nextData]] doesn't matter. This may depend on
  *   any of the accumulators and producers.
  * @param accumulators
  *   a set of accumulators, which basically represent some internal state. Each
  *   accumulator is bound to a [[Param]] and has (1) an initial value (which
  *   <i>cannot</i> use any of the accumulators or producers), (2) a `next`
  *   expression (which may use any of the accumulators and producers), and (3)
  *   an optional delay (in time steps) before the accumulator can be updated.
  * @param producers
  *   a set of stream producers that this expression reads. Each producer is
  *   bound to a [[Param]] and has (1) the stream itself (which <i>cannot</i>
  *   depend on any of the accumulators or producers), along with (2) a `ready`
  *   expression. The data from the producer stream will only be consumed when
  *   `ready` evaluates to `true`.
  */
case class StmBuild(
    n: Expr,
    delay: Expr,
    initData: Expr,
    nextData: Expr,
    valid: Expr,
    accumulators: Map[Param, (Expr, Expr, Expr)],
    producers: Map[Param, (Expr, Expr, Expr)]
)(typ: Type = Missing, val annotations: Set[StmBuildAnnotation] = Set())
    extends Expr(
      Seq(n, delay, initData, nextData, valid)
        ++ accumulators
          .flatMap({ case (x, (init, next, delay)) =>
            Seq(x, init, next, delay)
          })
        ++ producers
          .flatMap({ case (x, (stm, ready, delay)) =>
            Seq(x, stm, ready, delay)
          }): _*
    )(typ) {

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(n, delay, initData, nextData, valid, eqns @ _*)
          if eqns.length % 4 == 0 =>
        var accumulators = Map[Param, (Expr, Expr, Expr)]()
        var producers = Map[Param, (Expr, Expr, Expr)]()
        for (i <- 0 until eqns.length / 4) {
          val x = eqns(4 * i).asInstanceOf[Param]
          (x.typ, eqns(4 * i + 1), eqns(4 * i + 2), eqns(4 * i + 3)) match {
            case (_: TyStm, stm, ready, delay) =>
              producers += (x -> (stm, ready, delay))
            case (TyData(_), init, next, delay) =>
              accumulators += (x -> (init, next, delay))
            case _ =>
              throw new BadRebuildError(this, newChildren)
          }
        }
        StmBuild(
          n,
          delay,
          initData,
          nextData,
          valid,
          accumulators,
          producers
        )(typ, this.annotations)
      case _ => throw new BadRebuildError(this, newChildren)
    }
  }

  val namesDefinedHere: Set[Param] = {
    this.accumulators.keySet ++ this.producers.keySet
  }

  assertNoFreeVarsInSink()

  @elidable(ASSERTION)
  private def assertNoFreeVarsInSink(): Unit = {
    annotations
      .collect({ case SinkAnnotation(sink) => sink })
      .foreach({ sink =>
        val freeVars = sink.freeVars.diff(this.namesDefinedHere)
        val str = freeVars.toSeq.map(_.name).sorted.mkString(", ")
        assert(freeVars.isEmpty, s"sink annotation has free variables: $str")
      })
  }

  def initOrStm(x: Param): Expr = {
    val (init, _, _) = this.accumulators.getOrElse(x, this.producers(x))
    init
  }

  def nextOrReady(x: Param): Expr = {
    val (_, next, _) = this.accumulators.getOrElse(x, this.producers(x))
    next
  }

  override def alphaEquals(obj: Expr): Boolean = {
    obj match {
      case that: StmBuild =>
        if (this eq that) {
          true
        } else if (!(this.n alphaEquals that.n)) {
          false
        } else if (!(this.delay alphaEquals that.delay)) {
          false
        } else if (!(this.initData alphaEquals that.initData)) {
          false
        } else if (this.accumulators.size != that.accumulators.size) {
          false
        } else if (this.producers.size != that.producers.size) {
          false
        } else {
          assert(this.namesDefinedHere.size == that.namesDefinedHere.size)
          existsVarRenamingThatMakesEqual(
            // Use the accumulator names as a hint for finding the right
            // pairing (if one exists).
            // If two streams are equal, I think they'll *usually* have the
            // same, or at least very similar, accumulator names
            domain = this.namesDefinedHere.toSeq.sortBy(_.name),
            codomain = that.namesDefinedHere.toSeq.sortBy(_.name),
            map = Map(),
            inverse = Map(),
            that
          )
        }
      case _ => false
    }
  }

  /** Basically just brute-force check through all the possible mappings from
    * one set of variables to the other. This has at least O(n!) runtime (where
    * n is the number of accumulator variables)! D: However, in practice,
    * StmBuilds usually don't have <i>that</i> many accumulators and different
    * accumulators have different seeds, so it shouldn't be too bad.
    */
  private def existsVarRenamingThatMakesEqual(
      domain: Seq[Param],
      codomain: Seq[Param],
      map: Map[Param, Param],
      inverse: Map[Param, Param],
      that: StmBuild
  ): Boolean = {
    implicit val c: Canonicalizer = NoOpCanonicalizer
    if (map.size == domain.size) {
      // We have a full candidate mapping, so check equality
      assert(domain.forall(x => inverse(map(x)) == x))
      assert(codomain.forall(y => map(inverse(y)) == y))
      val freshVarByPair = map.map({ case (x, y) =>
        (x, y) -> (if (x.typ != Missing) Param("p")(x.typ)
                   else Param("p")(y.typ))
      })
      // Need to use separate substitutions in case one of the streams refers
      // to a free variable and that same variable happens to be bound in the
      // other stream
      val thisSubs: Map[Expr, Expr] =
        freshVarByPair.map({ case ((x, _), fresh) =>
          x -> fresh.rebuild(x.typ)
        })
      val thatSubs: Map[Expr, Expr] =
        freshVarByPair.map({ case ((_, y), fresh) =>
          y -> fresh.rebuild(y.typ)
        })
      val eqnsMatch = map.forall({ case (x, y) =>
        (this.nextOrReady(x).subAndEraseType(thisSubs) alphaEquals
          that.nextOrReady(y).subAndEraseType(thatSubs))
      })
      eqnsMatch &&
      (this.nextData.subAndEraseType(thisSubs) alphaEquals
        that.nextData.subAndEraseType(thatSubs)) &&
      (this.valid.subAndEraseType(thisSubs) alphaEquals
        that.valid.subAndEraseType(thatSubs))
    } else {
      // Don't have a full candidate mapping yet, so recurse
      val x = domain(map.size)
      val xDelay = if (this.accumulators.contains(x)) {
        val (_, _, delay) = this.accumulators(x)
        delay
      } else {
        val (_, _, delay) = this.producers(x)
        delay
      }
      codomain.exists(y => {
        val yDelay = if (that.accumulators.contains(y)) {
          val (_, _, delay) = that.accumulators(y)
          delay
        } else {
          val (_, _, delay) = that.producers(y)
          delay
        }
        (!inverse.isDefinedAt(y)
        && (this.initOrStm(x) alphaEquals that.initOrStm(y))
        && (xDelay alphaEquals yDelay)
        && existsVarRenamingThatMakesEqual(
          domain,
          codomain,
          map + (x -> y),
          inverse + (y -> x),
          that
        ))
      })
    }
  }
}

/** Access the data of another stream.
  *
  * This must only be used inside a [[StmBuild]], and the input to [[StmData]]
  * must be a stream accumulator within that [[StmBuild]].
  *
  * @param s
  *   the stream whose data to access.
  */
case class StmData(s: Expr)(typ: Type = Missing) extends Expr(s)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(s) => StmData(s)(typ)
      case _      => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Bind a name to an input stream and use that name, possibly many times, to
  * produce an output stream.
  *
  * [[LetStm]] makes it possible to describe graphs of stream components in
  * which some stream producers have multiple consumers.
  *
  * ==Restrictions==
  *
  * No consumer can read the element at index `i + bufSize` before all consumers
  * have read the element at index `i`.
  *
  * ===Valid Example===
  *
  * The following expression is valid, even though the `StmMap` introduces a
  * delay of one cycle compared to directly reading the stream.
  * {{{
  *     letstm[1] s = ... in
  *     StmZip(s, StmMap(s, _ + 5))
  * }}}
  *
  * ===Invalid Example===
  *
  * The following example is invalid because the shared stream is read out of
  * order (assuming the shared stream has at least two elements).
  * {{{
  *     letstm[1] s = ... in
  *     StmConcat(s, s)
  * }}}
  *
  * But if you buffer all `n` elements of the stream, then the expression will
  * be valid.
  * {{{
  *   letstm[n] s = ... in
  *   StmConcat(s, s)
  * }}}
  *
  * @param bufSize
  *   the number of elements to buffer.
  * @param x
  *   name for the input stream.
  * @param in
  *   input stream.
  * @param out
  *   output stream, which may refer to the variable many times.
  */
case class LetStm(
    bufSize: Expr,
    x: Param,
    in: Expr,
    out: Expr
)(typ: Type = Missing)
    extends Expr(bufSize, x, in, out)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(bufSize, x: Param, in, out) =>
        LetStm(bufSize, x, in, out)(typ)
      case _ => throw new BadRebuildError(this, newChildren)
    }
  }

  override def alphaEquals(obj: Expr): Boolean = {
    obj match {
      case that: LetStm =>
        if (!(this.in alphaEquals that.in)) {
          false
        } else if (this.x == that.x) {
          // Skip the substitution, which may be slow
          this.out alphaEquals that.out
        } else {
          val fresh = Param("equalsX")()
          val thisOutRenamed =
            this.out.subAndEraseType(this.x -> fresh)(NoOpCanonicalizer)
          val thatOutRenamed =
            that.out.subAndEraseType(that.x -> fresh)(NoOpCanonicalizer)
          thisOutRenamed alphaEquals thatOutRenamed
        }
      case _ => false
    }
  }
}

/** Constructs a fixed-length vector.
  *
  * Vectors are collections that support random access. Moreover, it is possible
  * to access <i>multiple</i> elements in the same step.
  *
  * @param len
  *   the length of the vector
  * @param f
  *   a function which, given an index `i`, returns the value at index `i`
  *   within the vector.
  */
case class VecBuild(len: Expr, f: Function /* Int => Expr */ )(
    typ: Type = Missing
) extends Expr(len, f)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(n, f) => VecBuild(n, f.asInstanceOf[Function])(typ)
      case _         => throw new BadRebuildError(this, newChildren)
    }
  }
}

/** Access an element within a vector.
  *
  * @param vec
  *   the vector to read from.
  * @param i
  *   the index within the vector to access. The index is zero-based.
  */
case class VecAccess(vec: Expr, i: Expr)(typ: Type = Missing)
    extends Expr(vec, i)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    newChildren match {
      case Seq(v, i) => VecAccess(v, i)(typ)
      case _         => throw new BadRebuildError(this, newChildren)
    }
  }
}

// ---------------------------------------------------------------------------------------------------------------------
// Extra, non-synthesizable nodes
// (Useful for evaluation and optimization)

/** A vector literal.
  *
  * Normally you would use [[VecBuild]]. However, [[VecLiteral]] is needed as it
  * is the result of evaluating a [[VecBuild]].
  *
  * @param elems
  *   the elements within the vector.
  */
case class VecLiteral(elems: Expr*)(typ: Type = Missing)
    extends Expr(elems: _*)(typ) {
  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    VecLiteral(newChildren: _*)(typ)
  }
}

/** Companion object for [[VecLiteral]].
  */
object VecLiteral {
  def ints(elems: Int*): VecLiteral = {
    VecLiteral(elems.map(n => IntCst(n)()): _*)()
  }
}

/** A stream literal.
  *
  * Normally you should use [[StmBuild]]. However, [[StmLiteral]] is needed as
  * it is the result of evaluating a [[StmLiteral]].
  *
  * @param physical
  *   the "physical prefix" of the steam, i.e., the sequence of outputs you'd
  *   get from the physical circuit before the logical outputs.
  * @param logical
  *   the logical elements of the stream.
  */
case class StmLiteral(
    physical: Seq[Expr],
    logical: Seq[Expr]
)(typ: Type)
    extends Expr(physical ++ logical: _*)(typ) {

  override def rebuild(typ: Type, newChildren: Seq[Expr]): Expr = {
    if (newChildren.length != this.children.length) {
      throw new BadRebuildError(this, newChildren)
    }
    val newPhysical = newChildren.take(this.physical.length)
    val newLogical = newChildren.drop(this.physical.length)
    StmLiteral(newPhysical, newLogical)(typ)
  }

  /** Flatten a [[StmLiteral]] whose elements are also [[StmLiteral]].
    */
  def flatten: StmLiteral = {
    require(this.physical.isEmpty)
    require(this.logical.forall({
      case StmLiteral(Seq(), _) => true
      case _                    => false
    }))
    StmLiteral(
      this.logical.flatMap(e => e.asInstanceOf[StmLiteral].logical): _*
    )()
  }

  def dropPhysical(expectedLen: Int = -1): StmLiteral = {
    assert(
      expectedLen < 0 || this.physical.length == expectedLen,
      s"expected the physical prefix to have a length of $expectedLen, but found ${this.physical.length}"
    )
    this.copy(physical = Seq())(typ = this.typ)
  }
}

/** Companion object for [[StmLiteral]].
  */
object StmLiteral {

  def apply(logical: Expr*)(typ: Type = Missing): StmLiteral = {
    StmLiteral(Seq(), logical)(typ)
  }

  def ints(elems: Int*): StmLiteral = {
    StmLiteral(elems.map(C(_)()): _*)()
  }
}

/** A node outside the core IR.
  *
  * This can be used to define syntax sugar (e.g., `StmMap`, `VecReduce`).
  */
sealed abstract class SyntaxSugar(children: Expr*)(typ: Type)
    extends Expr(children: _*)(typ) {

  /** The precedence of this expression. See [[Precedence]].
    */
  def precedence: Int = Precedence.FunCall

  /** See [[mhir.ir.ExprPrinter.displayOneLine]].
    *
    * @note
    *   there is no need to wrap the final result in parentheses; that will be
    *   handled outside this method.
    */
  def displayOneLine(): String = {
    ExprPrinter.displayFunCallOneLine(this.className, this.children)
  }

  /** Convert this expression to a string, with this expression being wrapped.
    *
    * @note
    *   there is no need to wrap the final result in parentheses; that will be
    *   handled outside this method.
    */
  def displayMultiLine(maxWidth: Int): String = {
    ExprPrinter.displayFunCallMultiLine(this.className, this.children, maxWidth)
  }

  def typecheck(
      context: Map[Param, Type],
      constValues: Map[Param, Expr]
  )(implicit c: Canonicalizer): Expr

  def sugarSubAndKeepType(
      subs: Map[Expr, Expr]
  )(implicit c: Canonicalizer): Expr = {
    this.rebuild(
      this.typ.substitute(subs),
      this.children.map(e => e.subPreserveType(subs))
    )
  }

  def sugarSubAndEraseType(
      subs: Map[Expr, Expr]
  )(implicit c: Canonicalizer): Expr = {
    this.rebuildAndEraseType(this.children.map(e => e.subAndEraseType(subs)))
  }

  def annotateFuncSyntaxSugar(typ: Type*): Expr = this
}

/** Syntax sugar that has already undergone name resolution.
  *
  * Name resolution happens during type checking. It is only after this that
  * lowering can happen; before name resolution, we don't know which
  * implementation will be chosen.
  */
abstract class ResolvedSyntaxSugar(children: Expr*)(typ: Type)
    extends SyntaxSugar(children: _*)(typ) {

  /** Remove syntax sugar from this node and its children.
    *
    * If this expression has already been type checked, this method <i>MUST</i>
    * return the flattened version of that same type. This method <i>MAY</i>
    * assume that the expression has already been type checked, but it is
    * acceptable to gracefully handle the case where it has not yet been type
    * checked. (This would make it easier to test expressions where lowering
    * does not require the type.)
    */
  def lowerSyntaxSugar(implicit c: Canonicalizer): Expr
}

/** Syntax sugar that has not yet undergone name resolution.
  *
  * @note
  *   it is important that the [[typ]] of this node be [[Missing]]. Otherwise,
  *   we might (in principle) end up in a situation where the type checker skips
  *   this node (because it has a type already) but it has not yet undergone
  *   name resolution. This would be problematic because later steps (i.e.,
  *   lowering) rely on the fact that name resolution is done once type checking
  *   is done.
  */
abstract class UnresolvedSyntaxSugar(children: Expr*)
    extends SyntaxSugar(children: _*)(Missing)

package wacc.frontend.syntax

import cats.data.NonEmptyList

import parsley.Parsley
import parsley.ap._
import parsley.generic
import parsley.position.pos

// Parser Bridge for position infomation [https://j-mie6.github.io/parsley/5.0/tutorial/parser-bridge-pattern.html]
trait ParserSingletonBridgePos[+A] extends generic.ErrorBridge {
    protected def con(pos: (Int, Int)): A
    def from(op: Parsley[?]): Parsley[A] = error(pos.map(this.con(_)) <* op)
    final def <#(op: Parsley[?]): Parsley[A] = this.from(op)
}

trait ParserBridgePos0[+A] extends ParserSingletonBridgePos[A] {
    def apply()(pos: (Int, Int)): A
    def apply(): Parsley[A] = error(pos.map(con))

    override final def con(pos: (Int, Int)): A = this.apply()(pos)
}

trait ParserBridgePos1[-A, +B] extends ParserSingletonBridgePos[A => B] {
    def apply(x: A)(pos: (Int, Int)): B
    def apply(x: Parsley[A]): Parsley[B] = error(ap1(pos.map(con), x))

    override final def con(pos: (Int, Int)): A => B = this.apply(_)(pos)
}

trait ParserBridgePos2[-A, -B, +C] extends ParserSingletonBridgePos[(A, B) => C] {
    def apply(x: A, y: B)(pos: (Int, Int)): C
    def apply(x: Parsley[A], y: => Parsley[B]): Parsley[C] = error(ap2(pos.map(con), x, y))

    override final def con(pos: (Int, Int)): (A, B) => C = this.apply(_, _)(pos)
}

trait ParserBridgePos3[-A, -B, -C, +D] extends ParserSingletonBridgePos[(A, B, C) => D] {
    def apply(x: A, y: B, z: C)(pos: (Int, Int)): D
    def apply(x: Parsley[A], y: => Parsley[B], z: => Parsley[C]): Parsley[D] = error(
      ap3(pos.map(con), x, y, z)
    )

    override final def con(pos: (Int, Int)): (A, B, C) => D = this.apply(_, _, _)(pos)
}

trait ParserBridgePos4[-A, -B, -C, -D, +E] extends ParserSingletonBridgePos[(A, B, C, D) => E] {
    def apply(x: A, y: B, z: C, a: D)(pos: (Int, Int)): E
    def apply(x: Parsley[A], y: => Parsley[B], z: => Parsley[C], a: => Parsley[D]): Parsley[E] =
        error(ap4(pos.map(con), x, y, z, a))

    override final def con(pos: (Int, Int)): (A, B, C, D) => E = this.apply(_, _, _, _)(pos)
}

trait ParserBridgePos5[-A, -B, -C, -D, -E, +F]
    extends ParserSingletonBridgePos[(A, B, C, D, E) => F] {
    def apply(x: A, y: B, z: C, a: D, b: E)(pos: (Int, Int)): F
    def apply(
        x: Parsley[A],
        y: => Parsley[B],
        z: => Parsley[C],
        a: => Parsley[D],
        b: => Parsley[E]
    ): Parsley[F] =
        error(ap5(pos.map(con), x, y, z, a, b))

    override final def con(pos: (Int, Int)): (A, B, C, D, E) => F = this.apply(_, _, _, _, _)(pos)
}

// Trait declarations
sealed trait Position {
    val pos: (Int, Int)
}

sealed trait LValue extends Position
sealed trait RValue extends Position

sealed trait Stmt extends Position
sealed trait Expr extends RValue

type Stmts = NonEmptyList[Stmt]

sealed trait SynType
sealed trait PairElemType
sealed trait SynPairElemType extends PairElemType with SynType

sealed trait UnOpApp extends Expr {
    val arg: Expr
}
sealed trait BinOpApp extends Expr {
    val arg1: Expr
    val arg2: Expr
}

case class QualifiedName(name: String)

// Program
case class Program(imports: List[String], fs: List[GeneralFun], main: Stmts)(val pos: (Int, Int))
    extends Position
object Program extends ParserBridgePos3[List[String], List[GeneralFun], Stmts, Program]

sealed trait GeneralFun extends Position

case class Fun(
    isPublic: Boolean,
    retT: SynType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun
object Fun extends ParserBridgePos5[Boolean, SynType, Id, List[Parameter], Stmts, Fun] {
    override def labels: List[String] = List("function")
}

// Used for Imports
// case class ProgramWithImports(imports: List[String], fs: List[GeneralFun], main: Stmts)(val pos: (Int, Int))
//     extends Position

case class ExternalFun(
    retT: SynType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun

case class Parameter(paramType: SynType, name: Id)(val pos: (Int, Int))
object Parameter extends ParserBridgePos2[SynType, Id, Parameter] {
    override def labels: List[String] = List("parameter")
}

// Statements
case class Skip()(val pos: (Int, Int)) extends Stmt
object Skip extends ParserBridgePos0[Skip]

case class VarDeclaration(
    varType: SynType,
    name: Id,
    value: RValue
)(val pos: (Int, Int))
    extends Stmt
object VarDeclaration extends ParserBridgePos3[SynType, Id, RValue, VarDeclaration] {
    override def labels: List[String] = List("declaration")
}

case class Assign(targ: LValue, value: RValue)(val pos: (Int, Int)) extends Stmt
object Assign extends ParserBridgePos2[LValue, RValue, Assign] {
    override def labels: List[String] = List("assignment")
}

case class Read(targ: LValue)(val pos: (Int, Int)) extends Stmt
object Read extends ParserBridgePos1[LValue, Read]

case class Free(expr: Expr)(val pos: (Int, Int)) extends Stmt
object Free extends ParserBridgePos1[Expr, Free]

case class Return(expr: Expr)(val pos: (Int, Int)) extends Stmt
object Return extends ParserBridgePos1[Expr, Return]

case class Exit(code: Expr)(val pos: (Int, Int)) extends Stmt
object Exit extends ParserBridgePos1[Expr, Exit]

case class Print(ln: Boolean, expr: Expr)(val pos: (Int, Int)) extends Stmt
object Print extends ParserBridgePos2[Boolean, Expr, Print]

case class If(cond: Expr, thenB: Stmts, elseB: Stmts)(val pos: (Int, Int)) extends Stmt
object If extends ParserBridgePos3[Expr, Stmts, Stmts, If] {
    override def labels: List[String] = List("conditional")
}

case class While(cond: Expr, body: Stmts)(val pos: (Int, Int)) extends Stmt
object While extends ParserBridgePos2[Expr, Stmts, While] {
    override def labels: List[String] = List("while loop")
}

case class Block(statements: Stmts)(val pos: (Int, Int)) extends Stmt // [stmt,..,stmt]
object Block extends ParserBridgePos1[Stmts, Block] {
    override def labels: List[String] = List("block")
}

// Unary Operator Application
case class Not(arg: Expr)(val pos: (Int, Int)) extends UnOpApp
object Not extends ParserBridgePos1[Expr, Not] {
    override def labels: List[String] = List(Labels.UnOp.str)
}

case class Neg(arg: Expr)(val pos: (Int, Int)) extends UnOpApp
object Neg extends ParserBridgePos1[Expr, Neg] {
    override def labels: List[String] = List(Labels.UnOp.str)
}

case class Len(arg: Expr)(val pos: (Int, Int)) extends UnOpApp
object Len extends ParserBridgePos1[Expr, Len] {
    override def labels: List[String] = List(Labels.UnOp.str)
}

case class Ord(arg: Expr)(val pos: (Int, Int)) extends UnOpApp
object Ord extends ParserBridgePos1[Expr, Ord] {
    override def labels: List[String] = List(Labels.UnOp.str)
}

case class Chr(arg: Expr)(val pos: (Int, Int)) extends UnOpApp
object Chr extends ParserBridgePos1[Expr, Chr] {
    override def labels: List[String] = List(Labels.UnOp.str)
}

// Binary Operator Application
case class Mul(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Mul extends ParserBridgePos2[Expr, Expr, Mul] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Div(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Div extends ParserBridgePos2[Expr, Expr, Div] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Mod(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Mod extends ParserBridgePos2[Expr, Expr, Mod] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Add(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Add extends ParserBridgePos2[Expr, Expr, Add] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Sub(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Sub extends ParserBridgePos2[Expr, Expr, Sub] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Gt(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Gt extends ParserBridgePos2[Expr, Expr, Gt] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Geq(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Geq extends ParserBridgePos2[Expr, Expr, Geq] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Lt(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Lt extends ParserBridgePos2[Expr, Expr, Lt] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Leq(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Leq extends ParserBridgePos2[Expr, Expr, Leq] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Eq(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Eq extends ParserBridgePos2[Expr, Expr, Eq] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Neq(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Neq extends ParserBridgePos2[Expr, Expr, Neq] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class And(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object And extends ParserBridgePos2[Expr, Expr, And] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

case class Or(arg1: Expr, arg2: Expr)(val pos: (Int, Int)) extends BinOpApp
object Or extends ParserBridgePos2[Expr, Expr, Or] {
    override def labels: List[String] = List(Labels.BinOp.str)
}

// Expressions (contains literals)
case class FunCall(fName: Id, args: List[Expr])(val pos: (Int, Int)) extends RValue
object FunCall extends ParserBridgePos2[Id, List[Expr], FunCall] {
    override def labels: List[String] = List("function call")
}

case class FstPairElem(arg: LValue)(val pos: (Int, Int)) extends LValue with RValue
object FstPairElem extends ParserBridgePos1[LValue, FstPairElem]

case class SndPairElem(arg: LValue)(val pos: (Int, Int)) extends LValue with RValue
object SndPairElem extends ParserBridgePos1[LValue, SndPairElem]

case class ArrayElem(ref: Id, indices: List[Expr])(val pos: (Int, Int)) extends Expr with LValue
object ArrayElem extends ParserBridgePos2[Id, List[Expr], ArrayElem]

case class Id(v: String | QualifiedName)(val pos: (Int, Int)) extends Expr with LValue
object Id extends ParserBridgePos1[String | QualifiedName, Id] {
    override def labels: List[String] = List("identifier")
}

case class IntL(v: Int)(val pos: (Int, Int)) extends Expr
object IntL extends ParserBridgePos1[Int, IntL] {
    override def labels: List[String] = List("integer")
}

case class BoolL(v: Boolean)(val pos: (Int, Int)) extends Expr
object BoolL extends ParserBridgePos1[Boolean, BoolL] {
    override def labels: List[String] = List("boolean")
}

case class CharL(v: Char)(val pos: (Int, Int)) extends Expr
object CharL extends ParserBridgePos1[Char, CharL] {
    override def labels: List[String] = List("char")
}

case class StringL(v: String)(val pos: (Int, Int)) extends Expr
object StringL extends ParserBridgePos1[String, StringL] {
    override def labels: List[String] = List("string")
}

case class ArrayL(v: List[Expr])(val pos: (Int, Int)) extends RValue
object ArrayL extends ParserBridgePos1[List[Expr], ArrayL] {
    override def labels: List[String] = List(Labels.Assignment.str)
}

case class ArraySL(s: Expr)(val pos: (Int, Int)) extends RValue
object ArraySL extends ParserBridgePos1[Expr, ArraySL] {
    override def labels: List[String] = List(Labels.Assignment.str)
}

case class PairL(firstV: Expr, secondV: Expr)(val pos: (Int, Int)) extends RValue
object PairL extends ParserBridgePos2[Expr, Expr, PairL] {
    override def labels: List[String] = List(Labels.Assignment.str)
}

// Types
case class IntT()(val pos: (Int, Int)) extends SynPairElemType
object IntT extends ParserBridgePos0[IntT]

case class BoolT()(val pos: (Int, Int)) extends SynPairElemType
object BoolT extends ParserBridgePos0[BoolT]

case class CharT()(val pos: (Int, Int)) extends SynPairElemType
object CharT extends ParserBridgePos0[CharT]

case class StringT()(val pos: (Int, Int)) extends SynPairElemType
object StringT extends ParserBridgePos0[StringT]

case class ArrayT(elemT: SynType)(val pos: (Int, Int)) extends SynPairElemType
object ArrayT extends ParserBridgePos1[SynType, ArrayT] {
    override def labels: List[String] = List("array")
}

case class PairT(firstT: PairElemType, secondT: PairElemType)(val pos: (Int, Int)) extends SynType
object PairT extends ParserBridgePos2[PairElemType, PairElemType, PairT] {
    override def labels: List[String] = List("pair")
}

case class ErasedPairT()(val pos: (Int, Int)) extends PairElemType
object ErasedPairT extends ParserBridgePos0[ErasedPairT] {
    override def labels: List[String] = List("erased pair")
}

// Null
case class NullPair()(val pos: (Int, Int)) extends Expr
object NullPair extends ParserBridgePos0[NullPair]

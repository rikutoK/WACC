package wacc.frontend.semantics

import cats.data.NonEmptyList

sealed trait SemType
case object ? extends SemType
sealed class KnownType extends SemType
case object IntST extends KnownType
case object BoolST extends KnownType
case object CharST extends KnownType
case object StringST extends KnownType
case class ArrayST(elemT: SemType) extends KnownType
case class PairST(firstT: SemType, secondT: SemType) extends KnownType

// trait declarations
sealed trait LValue extends TypeInfo, Position
sealed trait RValue extends TypeInfo, Position

sealed trait Position {
    val pos: (Int, Int)
}

sealed trait TypeInfo {
    val semType: SemType
}

sealed trait Stmt extends Position
sealed trait Expr extends RValue, TypeInfo, Position

type Stmts = NonEmptyList[Stmt]

sealed trait UnOpApp extends Expr {
    val arg: Expr
}

sealed trait BinOpApp extends Expr {
    val arg1: Expr
    val arg2: Expr
}

sealed trait PairElem extends LValue with RValue {
    val arg: LValue
    val semType: SemType
}

sealed trait GeneralFun extends Position {
    val retT: SemType
    val name: Id
    val params: List[Parameter]
    val body: Stmts
}

// These are functions that are imported
case class ExternalFun(
    retT: SemType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun

case class Program(fs: List[GeneralFun], main: Stmts)(val pos: (Int, Int))

case class Fun(
    isPublic: Boolean,
    retT: SemType,
    name: Id,
    params: List[Parameter],
    body: Stmts
)(val pos: (Int, Int))
    extends GeneralFun

case class Parameter(paramType: SemType, name: Id)(val pos: (Int, Int))

// Statements
case class Skip()(val pos: (Int, Int)) extends Stmt

case class VarDeclaration(
    varType: SemType,
    name: Id,
    value: RValue
)(val pos: (Int, Int))
    extends Stmt

case class Assign(targ: LValue, value: RValue)(val pos: (Int, Int)) extends Stmt

case class Read(targ: LValue)(val pos: (Int, Int)) extends Stmt

case class Free(expr: Expr)(val pos: (Int, Int)) extends Stmt

case class Return(expr: Expr)(val pos: (Int, Int)) extends Stmt

case class Exit(code: Expr)(val pos: (Int, Int)) extends Stmt

case class Print(ln: Boolean, expr: Expr)(val pos: (Int, Int)) extends Stmt

case class If(cond: Expr, thenB: Stmts, elseB: Stmts)(val pos: (Int, Int)) extends Stmt

case class While(cond: Expr, body: Stmts)(val pos: (Int, Int)) extends Stmt

case class Block(statements: Stmts)(val pos: (Int, Int)) extends Stmt

// Unary Operator Application
case class Not(arg: Expr, val semType: SemType)(val pos: (Int, Int)) extends UnOpApp

case class Neg(arg: Expr, val semType: SemType)(val pos: (Int, Int)) extends UnOpApp

case class Len(arg: Expr, val semType: SemType)(val pos: (Int, Int)) extends UnOpApp

case class Ord(arg: Expr, val semType: SemType)(val pos: (Int, Int)) extends UnOpApp

case class Chr(arg: Expr, val semType: SemType)(val pos: (Int, Int)) extends UnOpApp

// Binary Operator Application
case class Mul(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Div(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Mod(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Add(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Sub(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Gt(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Geq(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Lt(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Leq(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Eq(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Neq(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class And(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

case class Or(arg1: Expr, arg2: Expr, val semType: SemType)(val pos: (Int, Int)) extends BinOpApp

// Expressions (contains literals)
case class FunCall(fName: Id, args: List[Expr], val semType: SemType)(val pos: (Int, Int))
    extends RValue

case class FstPairElem(arg: LValue, val semType: SemType)(val pos: (Int, Int)) extends PairElem

case class SndPairElem(arg: LValue, val semType: SemType)(val pos: (Int, Int)) extends PairElem

case class ArrayElem(ref: Id, indexies: List[Expr], val semType: SemType)(val pos: (Int, Int))
    extends Expr
    with LValue

case class Id(v: String, val semType: SemType)(val pos: (Int, Int)) extends Expr with LValue

case class IntL(v: Int)(val pos: (Int, Int)) extends Expr {
    val semType = IntST
}

case class BoolL(v: Boolean)(val pos: (Int, Int)) extends Expr {
    val semType = BoolST
}

case class CharL(v: Char)(val pos: (Int, Int)) extends Expr {
    val semType = CharST
}

case class StringL(v: String)(val pos: (Int, Int)) extends Expr {
    val semType = StringST
}

case class ArrayL(v: List[Expr], val semType: SemType)(val pos: (Int, Int)) extends RValue

case class ArraySL(s: Expr, val semType: SemType)(val pos: (Int, Int)) extends RValue

case class PairL(firstV: Expr, secondV: Expr, val semType: SemType)(val pos: (Int, Int))
    extends RValue

// Null
case class NullPair(val semType: SemType)(val pos: (Int, Int)) extends Expr

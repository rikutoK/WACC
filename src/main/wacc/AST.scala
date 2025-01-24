// trait declarations
sealed trait Program
sealed trait Stmt
sealed trait Expr
sealed trait Type
sealed trait Liter

// for providing error locations
case class Position(line: Int, col: Int)
case class ASTNode[T](node: T, pos: Position)

// Program
case class Program(fs: List[ASTNode[Fun]], main: ASTNode[Stmt]) extends Program
case class Fun(retT: ASTNode[Type], name: ASTNode[String], params: List[ASTNode[Parameter]], body: Stmt)
case class Parameter(paramType: ASTNode[Type], name: ASTNode[String])

// Statements
case object Skip extends Stmt
case class VarDeclaration(varType: ASTNode[Type], name: ASTNode[String], value: ASTNode[Expr]) extends Stmt
case class Assign(targ: ASTNode[Expr], value: ASTNode[Expr]) extends Stmt
case class Read(targ: ASTNode[Expr]) extends Stmt
case class Free(expr: ASTNode[Expr]) extends Stmt
case class Return(expr: ASTNode[Expr]) extends Stmt
case class Exit(code: ASTNode[Expr]) extends Stmt
case class If(cond: ASTNode[Expr], thenB: ASTNode[Stmt], elseB: ASTNode[Stmt]) extends Stmt
case class While(cond: ASTNode[Expr], body: ASTNode[Stmt]) extends Stmt
case class Block(statements: List[ASTNode[Stmt]]) extends Stmt  // [Begin,..,End]

// Expressions
case class BinOp(lArg: ASTNode[Expr], op: ASTNode[String], rArg: ASTNode[Expr]) extends Expr
case class UnOp(op: ASTNode[String], arg: ASTNode[Expr]) extends Expr
case class FunCall(fName: ASTNode[String], args: List[ASTNode[Expr]]) extends Expr
case class Id(v: ASTNode[String]) extends Expr

// Types
case object IntT extends Type
case object BoolT extends Type
case object CharT extends Type
case object StringT extends Type
case class ArrayT(elemT: ASTNode[Type]) extends Type
case class Pair(firstT: ASTNode[Type], secondT: ASTNode[Type]) extends Type

// Literals - also used in Expressions
case class IntL(v: Int) extends Liter with Expr
case class BoolL(v: Boolean) extends Liter with Expr
case class CharL(v: Char) extends Liter with Expr
case class StringL(v: String) extends Liter with Expr
case object PairL extends Liter with Expr  // null

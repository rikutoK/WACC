// trait declarations
sealed trait Program
sealed trait Stmt
sealed trait Expr
sealed trait Type
sealed trait Liter

// Program
case class Program(fs: List[Function], main: Stmt)extends Program
case class Fun(retT: Type, name: String, params: List[Parameter], body: Stmt)
case class Parameter(paramType: Type, name: String)

// Statements
case object Skip extends Stmt
case class VarDeclaration(varType: Type, name: String, value: Expr) extends Stmt
case class Assign(targ: Expr, value: Expr) extends Stmt
case class Read(targ: Expr) extends Stmt
case class Free(expr: Expr) extends Stmt
case class Return(expr: Expr) extends Stmt
case class Exit(code: Expr) extends Stmt
case class If(cond: Expr, thenB: Stmt, elseB: Option[Stmt]) extends Stmt
case class While(cond: Expr, body: Stmt) extends Stmt
case class Block(statements: List[Statement]) extends Stmt  // [Begin,..,End]

// Expressions
case class BinOp(lArg: Expr, op: String, rArg: Expr) extends Expr
case class UnOp(op: String, Arg: Expr) extends Expr
case class funCall(fName: String, args: List[Expr]) extends Expr
case class Id(v: String) extends Expr

// Types
case object IntT extends Type
case object BoolT extends Type
case object CharT extends Type
case object StringT extends Type
case class ArrayT(elemT: Type) extends Type
case class Pair(firstT: Type, secondT: Type) extends Type

// Literals - also used in Expressions
case class IntL(v: Int) extends Liter with Expr
case class BoolL(v: Boolean) extends Liter with Expr
case class CharL(v: Char) extends Liter with Expr
case class StringL(v: String) extends Liter with Expr
case class ArrayL(v: List[Type]) extends Liter with Expr
case object PairL extends Liter with Expr  // null

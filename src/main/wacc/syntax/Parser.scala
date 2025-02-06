package wacc.syntax

import java.io.File
import scala.util.Try

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many, some, pure, notFollowedBy}
import parsley.combinator.{sepBy, sepBy1, optionalAs}
import parsley.character.{whitespace}
import parsley.errors.combinator.ErrorMethods

import lexer.implicits.implicitSymbol
import lexer.{char, string, integer, identifier, fully, digit}
import parsley.expr.precedence
import parsley.expr.Ops
import parsley.expr.chain.{postfix1, prefix1}
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}

import parsley.debug._
import cats.data.NonEmptyList
import wacc.{WaccErrorBuilder, Error}

implicit val profiler: Profiler = new Profiler

enum Labels(val str: String):
  case Assignment extends Labels("assignment")

object parser {

    private val errorBuilder: WaccErrorBuilder = WaccErrorBuilder()

    def parse(input: String): Result[Error, Program] = parser.parse(input)(using errorBuilder)

    def parseFileFromFilename(filename: String): Try[Result[Error, Program]] =
        parser.parseFile(new File(filename))(using errorBuilder)

    private val parser = fully(program)

    val skipWhitespace = many(whitespace.void).void.hide

    // Literals
    private lazy val intLiter: Parsley[Expr] = IntL(integer).label("integer")

    private lazy val boolLiter: Parsley[Expr] =
        BoolL("true".as(true) | "false".as(false)).label("boolean")

    private lazy val charLiter: Parsley[Expr] = CharL(char).label("char")

    private lazy val strLiter: Parsley[Expr] = StringL(string).label("string")

    private lazy val pairLiter: Parsley[Expr] =
        NullPair.from(implicitSymbol("null"))

    private lazy val id: Parsley[Id] = Id(identifier).label("identifier")

    private lazy val arrayElem =
        atomic(ArrayElem(id, some("[" ~> expr <~ "]"))).label("array element")

    // Types
    private lazy val synType: Parsley[SynType] = arrayType
        | pairType
        | baseType

    private lazy val baseType = IntT.from(implicitSymbol("int"))
        | BoolT.from(implicitSymbol("bool"))
        | CharT.from(implicitSymbol("char"))
        | StringT.from(implicitSymbol("string"))

    private lazy val arrayType: Parsley[SynPairElemType] = atomic(
      postfix1(baseType | pairType)(ArrayT.from("[" <~> "]"))
    ).label("array type")

    private lazy val pairType: Parsley[SynType] = atomic(
      PairT("pair" ~> "(" ~> pairElemType, "," ~> pairElemType <~ ")").label("pair type")
    )

    private lazy val pairElemType = arrayType
        | baseType
        | ErasedPairT.from(implicitSymbol("pair")).label("erased pair")

    // Expressions
    private lazy val expr: Parsley[Expr] =
        precedence(
          intLiter,
          boolLiter,
          pairLiter,
          strLiter,
          charLiter,
          arrayElem,
          id,
          "(" ~> expr <~ ")"
        )(
          Ops(Prefix)(
            Not.from("!"),
            Neg.from(notFollowedBy("-" ~> digit) ~> "-"),
            Len.from("len"),
            Ord.from("ord"),
            Chr.from("chr")
          ),
          Ops(InfixL)(
            Mul.from("*"),
            Mod.from("%"),
            Div.from("/")
          ),
          Ops(InfixL)(
            Add.from("+"),
            Sub.from("-")
          ),
          Ops(InfixN)(
            Gt.from(">"),
            Geq.from(">="),
            Lt.from("<"),
            Leq.from("<=")
          ),
          Ops(InfixN)(
            Eq.from("=="),
            Neq.from("!=")
          ),
          Ops(InfixR)(
            And.from("&&")
          ),
          Ops(InfixR)(
            Or.from("||")
          )
        ).label("operator")

    val returningBlock: PartialFunction[Stmts, Seq[String]] = {
        case stmts if returningStmt.isDefinedAt(stmts.last) => returningStmt(stmts.last)
    }

    def msg(input: String): Seq[String] = Seq(s"Expected a return statement, found $input")

    val returningStmt: PartialFunction[Stmt, Seq[String]] = {
        case If(cond, stmt1, stmt2)
            if returningBlock.isDefinedAt(stmt1) || returningBlock.isDefinedAt(stmt2) =>
            returningBlock.applyOrElse(stmt1, (_) => Seq.empty) ++ returningBlock.applyOrElse(
              stmt2,
              (_) => Seq.empty
            )
        case Block(stmts) if returningBlock.isDefinedAt(stmts) => returningBlock(stmts)
        case Skip()                                            => msg("skip")
        case VarDeclaration(_, _, _)                           => msg("variable declaration")
        case Assign(_, _)                                      => msg("assignment")
        case Read(_)                                           => msg("read")
        case Free(_)                                           => msg("free")
        case Print(_, _)                                       => msg("print")
        case While(_, _)                                       => msg("while")
    }

    private lazy val pairElem: Parsley[LValue & RValue] =
        prefix1(lvalue)(FstPairElem.from("fst") | SndPairElem.from("snd")).label("pair element")

    private lazy val lvalue: Parsley[LValue] = arrayElem
        | id
        | pairElem
    private lazy val rvalue: Parsley[RValue] = expr
        | ArrayL("[" ~> optionalAs(sepBy1(expr, ","), Nil) <~ "]").label(Labels.Assignment.toString())
        | PairL("newpair" ~> "(" ~> expr, "," ~> expr <~ ")").label(Labels.Assignment.toString())
        | FunCall("call" ~> id, "(" ~> sepBy(expr, ",") <~ ")").label("Function call")
        | pairElem.label(Labels.Assignment.toString())

    // program entry
    private lazy val program: Parsley[Program] =
        Program("begin" ~> many(atomic(function)), stmts <~ "end").label("program")
    private lazy val function: Parsley[Fun] = Fun(
      synType.label("return type"),
      id.label("function identifier"),
      ("(" ~> sepBy(parameter, ",") <~ ")").label("parameter list"),
      ("is" ~> stmts.guardAgainst(returningBlock) <~ "end").label("function body")
    ).label("function")

    private lazy val parameter: Parsley[Parameter] = Parameter(synType, id).label("parameter")

    // statements
    private lazy val stmts: Parsley[Stmts] = sepBy1(stmt, ";").map(NonEmptyList.fromListUnsafe(_))
      .explain("';' chains two statements together")
    private lazy val stmt: Parsley[Stmt] = (
      Skip.from(implicitSymbol("skip"))
          | (VarDeclaration(synType, id, "=" ~> rvalue))
              .label("declaration")
          | (Assign(lvalue, "=" ~> rvalue))
              .label("assigment")
          | (Read("read" ~> lvalue))
          | (Free("free" ~> expr))
          | (Return("return" ~> expr))
          | (Exit("exit" ~> expr))
          | (Print(pure(true), "println" ~> expr))
          | (Print(pure(false), "print" ~> expr))
          | (If("if" ~> expr, "then" ~> stmts, "else" ~> stmts <~ "fi"))
              .label("if statement")
          | (While("while" ~> expr, "do" ~> stmts <~ "done"))
              .label("while loop")
          | ("begin" ~> Block(stmts) <~ "end")
              .label("block")
    ).label("statement")
    .explain("expected a statement, such as a declaration, assignment, control flow, or function call")
}

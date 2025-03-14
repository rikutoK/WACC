package wacc.frontend.syntax

import java.io.File
import scala.util.Try
import cats.data.NonEmptyList

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many, some, pure, notFollowedBy, lookAhead}
import parsley.combinator.{sepBy, sepBy1}
import parsley.character.{whitespace}
import parsley.errors.combinator.{ErrorMethods}

import lexer.implicits.implicitSymbol
import lexer.{char, string, integer, identifier, fully, digit}
import parsley.expr.{precedence, Ops, InfixL, InfixN, InfixR, Prefix}
import parsley.expr.chain.{postfix, postfix1, prefix1}

import parsley.debug._

implicit val profiler: Profiler = new Profiler

enum Labels(val str: String):
    case Assignment extends Labels("assignment")
    case UnOp extends Labels("unary operator")
    case BinOp extends Labels("binary operator")

object parser {

    private val errorBuilder: WaccErrorBuilder = WaccErrorBuilder()

    def parse(input: String): Result[SyntaxError, Program] = parser.parse(input)(using errorBuilder)

    def parseFileFromFilename(filename: String): Try[Result[SyntaxError, Program]] =
        parser.parseFile(new File(filename))(using errorBuilder)

    // entry point into parser is program
    private val parser = fully(program)

    val skipWhitespace = many(whitespace.void).void.hide

    // Literals
    private lazy val intLiter: Parsley[Expr] = IntL(integer)

    private lazy val boolLiter: Parsley[Expr] =
        BoolL("true".as(true) | "false".as(false))

    private lazy val charLiter: Parsley[Expr] = CharL(char)

    private lazy val strLiter: Parsley[Expr] = StringL(string)

    private lazy val pairLiter: Parsley[Expr] =
        NullPair.from("null")

    private lazy val id: Parsley[Id] = Id(identifier)

    private lazy val arrayElem =
        ArrayElem(id, some("[" ~> expr <~ "]")).hide

    // Types
    private lazy val synType: Parsley[SynType] =
        postfix(baseType | pairType)(ArrayT.from("[" <~> "]"))

    private lazy val baseType = IntT.from("int")
        | BoolT.from("bool")
        | CharT.from("char")
        | StringT.from("string")

    private lazy val pairType: Parsley[SynType] =
        PairT("pair" ~> "(" ~> pairElemType, "," ~> pairElemType <~ ")")

    private lazy val pairElemType = notFollowedBy("pair" ~> "(") ~> ErasedPairT.from("pair")
        | postfix(baseType)(ArrayT.from("[" <~> "]"))
        | postfix1(pairType)(ArrayT.from("[" <~> "]"))

    // Expressions
    private lazy val expr: Parsley[Expr] =
        precedence(
          intLiter,
          boolLiter,
          pairLiter,
          strLiter,
          charLiter,
          notFollowedBy(identifier ~> "[") ~> Id(identifier),
          arrayElem,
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
        )

    val returningBlock: PartialFunction[Stmts, String] = {
        case stmts if returningStmt.isDefinedAt(stmts.last) => returningStmt(stmts.last)
    }

    def msg(input: String): String = s"$input, function bodies require returning blocks\n"

    val returningStmt: PartialFunction[Stmt, String] = {
        case If(cond, stmt1, stmt2)
            if returningBlock.isDefinedAt(stmt1) || returningBlock.isDefinedAt(stmt2) =>
            returningBlock.applyOrElse(stmt1, (_: Stmts) => "") +
                returningBlock.applyOrElse(stmt2, (_: Stmts) => "")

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
        prefix1(lvalue)(FstPairElem.from("fst") | SndPairElem.from("snd"))

    private lazy val lvalue: Parsley[LValue] = notFollowedBy(identifier ~> "[") ~> Id(identifier)
        | arrayElem.hide
        | pairElem
    private lazy val rvalue: Parsley[RValue] = ArraySL("newarray" ~> "[" ~> expr <~ "]")
        | expr
        | ArrayL("[" ~> sepBy(expr, ",") <~ "]")
        | PairL("newpair" ~> "(" ~> expr, "," ~> expr <~ ")")
        | FunCall("call" ~> id, "(" ~> sepBy(expr, ",") <~ ")")
        | pairElem.label(Labels.Assignment.toString())

    private lazy val _import: Parsley[String] = "import" ~> string

    private lazy val _public: Parsley[Boolean] = "public".as(true)
        | "private".as(false)
        | Parsley.pure(false)

    // program entry
    private lazy val program: Parsley[Program] =
        Program(many(_import), "begin" ~> many(function), stmts <~ "end")

    private lazy val function: Parsley[Fun] =
        atomic(lookAhead(_public ~> synType ~> id ~> "(")) ~> Fun(
          _public,
          synType,
          id,
          ("(" ~> sepBy(parameter, ",") <~ ")"),
          ("is" ~> stmts.unexpectedWhen(returningBlock) <~ "end")
        )

    private lazy val parameter: Parsley[Parameter] = Parameter(synType, id)

    // statements
    private lazy val stmts: Parsley[Stmts] = sepBy1(stmt, ";").map(NonEmptyList.fromListUnsafe(_))
    private lazy val stmt: Parsley[Stmt] = Skip.from("skip").hide
        | (VarDeclaration(synType, id, "=" ~> rvalue))
        | (Assign(lvalue, "=" ~> rvalue))
        | ((Read("read" ~> lvalue))
            | (Free("free" ~> expr))
            | (Return("return" ~> expr))
            | (Exit("exit" ~> expr))
            | (Print(pure(true), "println" ~> expr))
            | (Print(pure(false), "print" ~> expr)))
            .label("built-in function")
        | (If("if" ~> expr, "then" ~> stmts, "else" ~> stmts <~ ("fi")))
        | (While("while" ~> expr, "do" ~> stmts <~ "done"))
        | (Block("begin" ~> stmts <~ "end"))
}

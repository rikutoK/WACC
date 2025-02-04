package wacc

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many, some}
import parsley.character._
import parsley.combinator.{manyTill}
import parsley.position.pos
import parsley.character.{whitespace}
import parsley.expr.chain
import parsley.errors.combinator.ErrorMethods

import lexer.implicits.implicitSymbol
import lexer.{char, string, integer, identifier, fully}
import parsley.expr.precedence
import parsley.expr.Ops
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}
import scala.compiletime.ops.int

import parsley.debug._
implicit val profiler: Profiler = new Profiler

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(expr)

    val skipWhitespace = many(whitespace.void).void.hide

    private lazy val int_liter: Parsley[Expr] = IntL(integer)

    private lazy val bool_liter: Parsley[Expr] = BoolL("true".as(true) | "false".as(false))

    private lazy val char_liter: Parsley[Expr] = CharL(char)

    private lazy val str_liter: Parsley[Expr] = StringL(string)

    private lazy val pair_liter: Parsley[Expr] =
        NullPair.from(implicitSymbol("null"))

    private lazy val ident: Parsley[Expr] = Id(identifier)

    private lazy val array_elem = ArrayElem(identifier, some("[" ~> expr <~ "]"))

    private lazy val expr: Parsley[Expr] =
        precedence(
          int_liter,
          bool_liter,
          pair_liter,
          str_liter,
          char_liter,
          atomic(array_elem),
          ident,
          "(" ~> expr <~ ")"
        )(
          Ops(Prefix)(
            Not.from("!"),
            Neg.from("-"),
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
}

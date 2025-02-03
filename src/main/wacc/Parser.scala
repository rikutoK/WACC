package wacc

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many}
import parsley.character._
import parsley.combinator.{manyTill}
import parsley.position.pos
import parsley.character.{whitespace}
import parsley.expr.chain
import parsley.errors.combinator.ErrorMethods

import lexer.implicits.implicitSymbol
import lexer.{string, integer, identifier, fully}
import parsley.expr.precedence
import parsley.expr.Ops
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}
import scala.compiletime.ops.int

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(int_liter)

    val skipWhitespace = many(whitespace.void).void.hide

    private lazy val int_liter: Parsley[Expr] = IntL(integer)

    private lazy val bool_liter: Parsley[Expr] = BoolL("true".as(true) | "false".as(false))

    private lazy val char_liter: Parsley[Expr] = CharL(character)

    private lazy val character = noneOf('\\', '\'', '"')

    // TODO Disallow non-escaped special chars
    private lazy val str_liter: Parsley[Expr] = StringL(string)

    private lazy val ident: Parsley[Expr] = Id(identifier)

    private lazy val pair_liter = pos.flatMap(p => "null".as(NullPair()(p)))

    // val expr: Parsley[Expr] =
    // precedence(
    //     int_liter,
    //     bool_liter,
    //     char_liter,
    //     str_liter,
    //     pair_liter,
    //     "(" ~> expr <~ ")"
    //   )(
    //     Ops(Prefix)(
    //       "!".as(Not.apply),
    //       "-".as(Neg.apply),
    //       "len".as(Len.apply),
    //       "ord".as(Ord.apply),
    //       "chr".as(Chr.apply)
    //       ),
    //     Ops(InfixL)(
    //       "*".as(Mul.apply),
    //       "%".as(Mod.apply),
    //       "/".as(Div.apply)
    //       ),
    //     Ops(InfixL)(
    //       "+".as(Add.apply),
    //       "-".as(Sub.apply)
    //       ),
    //     Ops(InfixN)(
    //       ">".as(Gt.apply),
    //       ">=".as(Geq.apply),
    //       "<".as(Lt.apply),
    //       "<=".as(Leq.apply)
    //       ),
    //     Ops(InfixN)(
    //       "==".as(Eq.apply),
    //       "!=".as(Neq.apply)
    //       ),
    //     Ops(InfixR)(
    //       "&&".as(And.apply)
    //       ),
    //     Ops(InfixR)(
    //       "||".as(Or.apply)
    //       )
    // )   
}

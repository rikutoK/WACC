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
import parsley.expr.Prefix
import parsley.expr.Ops

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(atom)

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
    // precedence(???)(
    //     Ops(Prefix)("!".as(Not), "-".as(UnOp.Neg), "len".as(UnOp.Len), "ord".as(UnOp.Ord), "chr".as(UnOp.Chr)),
    //     Ops(InfixL)(???),
    //     Ops(InfixL)(???),
    //     Ops(InfixN)(???),
    //     Ops(InfixN)(???),
    //     Ops(InfixR)(???),
    //     Ops(InfixR)(???)
    // )

    private lazy val atom =
        int_liter | bool_liter | char_liter | str_liter | pair_liter // | "(" ~> expr <~ ")"
}

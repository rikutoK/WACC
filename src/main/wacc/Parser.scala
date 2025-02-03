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
import lexer.{integer, fully}
import parsley.expr.precedence
import parsley.expr.Prefix
import parsley.expr.Ops

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(atom)

    val skipWhitespace = many(whitespace.void).void.hide

    private lazy val int_liter: Parsley[Expr] = IntL(integer) // HAPPY

    private lazy val bool_liter: Parsley[Expr] = BoolL("true".as(true) | "false".as(false)) // HAPPY

    private lazy val char_liter: Parsley[Expr] = CharL(character) // HAPPY

    private lazy val str_liter: Parsley[Expr] = StringL(
      "\"" ~> manyTill(character, "\"").map(_.mkString)
    )

    pos.flatMap(p =>
        string("\"") ~> manyTill(character, string("\"")).map(c => StringL(c.mkString)(p))
    )

    private lazy val character = noneOf('\\', '\'', '"') // HAPPY

    // private lazy val pair_liter = "null".as(NullPair()) // HAPPY

    private lazy val unary_oper =
        "!".as(UnOp.Not) | "-".as(UnOp.Neg) | "len".as(UnOp.Len) | "ord".as(UnOp.Ord) | "chr".as(
          UnOp.Chr
        ) // HAPPY

    // private lazy val unary_expr: Parsley[Expr] = pos.flatMap(p =>
    //     (unary_oper <~> expr).map { case (op, e) =>
    //         UnOpApp(op, e)(p)
    //     } | atomic(atom)
    // )

    private lazy val binary_oper =
        "*".as(BinOp.Mul) | "/".as(BinOp.Div) | "%".as(BinOp.Mod) | "+".as(BinOp.Add) | "-".as(
          BinOp.Sub
        ) | ">".as(BinOp.Gt) | ">=".as(BinOp.Geq) | "<".as(BinOp.Lt) | "<=".as(BinOp.Leq) | "==".as(
          BinOp.Eq
        ) | "!=".as(BinOp.Neq) | "&&".as(BinOp.And) | "||".as(BinOp.Or) // HAPPY

    // private lazy val expr: Parsley[Expr] =
    //   precedence(

    //   )(
    //     Ops(Prefix)(unary_oper),
    //   )

    private lazy val atom =
        int_liter | bool_liter | char_liter | str_liter // |  pair_liter | "(" ~> expr <~ ")"
}

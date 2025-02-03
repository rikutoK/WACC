package wacc

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many}
import parsley.character._
import parsley.combinator.{manyTill}
import parsley.position.pos
import parsley.character.{whitespace}
import parsley.expr.chain
import parsley.errors.combinator.ErrorMethods

// import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

object parser {
    def parse(input: String): Result[String, Expr] = parser.parse(input)
    private val parser = fully(expr)

    val skipWhitespace = many(whitespace.void).void.hide

    private lazy val int_liter: Parsley[Expr] = (pos <~> integer).map { case (p, n) =>
        IntL(n.toInt)(p)
    }
    private lazy val bool_liter: Parsley[Expr] = pos.flatMap(p =>
        string("true").as(BoolL(true)(p)) |
            string("false").as(BoolL(false)(p))
    )
    private lazy val char_liter: Parsley[Expr] =
        pos.flatMap(p => (string("'") ~> character <~ string("'")).map(c => CharL(c)(p)))
    private lazy val str_liter: Parsley[Expr] = pos.flatMap(p =>
        string("\"") ~> manyTill(character, string("\"")).map(c => StringL(c.mkString)(p))
    )
    private lazy val character = noneOf('\\', '\'', '\"') | string("\\") ~> escaped_char
    private lazy val escaped_char = oneOf('0', 'b', 't', 'n', 'f', 'r', '\"', '\'', '\\')
    private lazy val pair_liter = pos.flatMap(p => string("null").as(NullPair()(p)))

    private lazy val unary_oper =
        (string("!").as(UnOp.Not) | string("-").as(UnOp.Neg) | string("len").as(UnOp.Len)
            | string("ord").as(UnOp.Ord) | string("chr").as(UnOp.Chr)) <~ skipWhitespace
    private lazy val unary_expr: Parsley[Expr] = pos.flatMap(p =>
        (unary_oper <~> expr).map { case (op, e) =>
            UnOpApp(op, e)(p)
        } | atomic(atom)
    )
    private lazy val binary_oper =
        (string("*").as(BinOp.Mul) | string("/").as(BinOp.Div) | string("%").as(BinOp.Mod)
            | string("+").as(BinOp.Add) | string("-").as(BinOp.Sub) | string(">").as(
              BinOp.Gt
            ) | string(">=").as(BinOp.Geq)
            | string("<").as(BinOp.Lt) | string("<=").as(BinOp.Leq) | string("==").as(
              BinOp.Eq
            ) | string("!=").as(BinOp.Neq)
            | string("&&").as(BinOp.And) | string("||").as(BinOp.Or)) <~ skipWhitespace
    private lazy val expr: Parsley[Expr] = pos.flatMap(p =>
        chain.left1(unary_expr)(
          binary_oper.map(op => (lhs: Expr, rhs: Expr) => BinOpApp(lhs, op, rhs)(p))
        )
    )
    private lazy val atom = (int_liter | bool_liter | char_liter | str_liter | pair_liter | string(
      "("
    ) ~> expr <~ string(")")) <~ skipWhitespace
}

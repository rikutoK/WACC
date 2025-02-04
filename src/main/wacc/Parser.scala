package wacc

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many, some, pure}
import parsley.combinator.{sepBy, sepBy1}
import parsley.character.{whitespace}
import parsley.errors.combinator.ErrorMethods

import lexer.implicits.implicitSymbol
import lexer.{char, string, integer, identifier, fully}
import parsley.expr.precedence
import parsley.expr.Ops
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}

import parsley.debug._
implicit val profiler: Profiler = new Profiler

object parser {
    def parse(input: String): Result[String, Type] = parser.parse(input)
    private val parser = fully(syn_type)

    val skipWhitespace = many(whitespace.void).void.hide


    // Literals
    private lazy val int_liter: Parsley[Expr] = IntL(integer)

    private lazy val bool_liter: Parsley[Expr] = BoolL("true".as(true) | "false".as(false))

    private lazy val char_liter: Parsley[Expr] = CharL(char)

    private lazy val str_liter: Parsley[Expr] = StringL(string)

    private lazy val pair_liter: Parsley[Expr] =
        NullPair.from(implicitSymbol("null"))

    private lazy val ident: Parsley[Id] = Id(identifier)

    private lazy val array_elem = ArrayElem(ident, some("[" ~> expr <~ "]"))

    // Types
    private lazy val syn_type: Parsley[SynType] = base_type
    // | pair_type
    // | array_type

    private lazy val base_type = IntT.from(implicitSymbol("int"))
      | BoolT.from(implicitSymbol("bool"))
      | CharT.from(implicitSymbol("char"))
      | StringT.from(implicitSymbol("string"))

    private lazy val array_type = ArrayT(syn_type <~ "[" <~ "]")

    private lazy val pair_type = atomic(PairT("pair" ~> "(" ~> pair_elem_type, "," ~> pair_elem_type <~ ")"))

    private lazy val pair_elem_type = base_type
      | array_type
      | ErasedPairT.from(implicitSymbol("pair"))

    
    // Expressions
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

    private lazy val program: Parsley[Program] = Program("begin" ~> many(function) <~ "end", stmt)
    private lazy val function: Parsley[Fun] = Fun(synType, ident, sepBy(parameter, ","), "is" ~> stmt <~ "end")
    private lazy val parameter: Parsley[Parameter] = Parameter(synType, ident)

    private lazy val synType: Parsley[SynType] = ???
    private lazy val lvalue: Parsley[LValue] = atomic(array_elem) 
        | ident
        | FstPairElem("fst" ~> ident)
        | SndPairElem("snd" ~> ident)
    private lazy val rvalue: Parsley[RValue] = expr
        | ArrayL("[" ~> sepBy1(expr, ",") <~ "]")
        | PairL("newpair" ~> "(" ~> expr, "," ~> expr <~ ")")
        | FunCall("call" ~> ident, "(" ~> sepBy(expr, ",") <~ ")")

    private lazy val stmt: Parsley[Stmt] = Skip.from(implicitSymbol("skip"))
        | VarDeclaration(synType, ident, "=" ~> rvalue)
        | Assign(lvalue, "=" ~> rvalue)
        | Read("read" ~> lvalue)
        | Free("free" ~> expr)
        | Return("return" ~> expr)
        | Exit("exit" ~> expr)
        | Print(pure(true), "println" ~> expr)
        | Print(pure(false), "print" ~> expr)
        | If("if" ~> expr, "then" ~> block, "else" ~> block <~ "fi")
        | While("while" ~> expr, "do" ~> block <~ "done")
        | "begin" ~> block <~ "end"

    private lazy val block = Block(sepBy1(stmt, ";"))
}

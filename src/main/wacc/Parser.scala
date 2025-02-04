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
import parsley.expr.chain.{postfix1}
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}

import parsley.debug._
implicit val profiler: Profiler = new Profiler

object parser {
    def parse(input: String): Result[String, Program] = parser.parse(input)
    private val parser = fully(program)

    val skipWhitespace = many(whitespace.void).void.hide


    // Literals
    private lazy val intLiter: Parsley[Expr] = IntL(integer)

    private lazy val boolLiter: Parsley[Expr] = BoolL("true".as(true) | "false".as(false))

    private lazy val charLiter: Parsley[Expr] = CharL(char)

    private lazy val strLiter: Parsley[Expr] = StringL(string)

    private lazy val pairLiter: Parsley[Expr] =
        NullPair.from(implicitSymbol("null"))

    private lazy val id: Parsley[Id] = Id(identifier)

    private lazy val arrayElem = ArrayElem(id, some("[" ~> expr <~ "]"))

    // Types
    private lazy val synType: Parsley[SynType] = atomic(arrayType)
     | pairType
     | baseType

    private lazy val baseType = IntT.from(implicitSymbol("int"))
      | BoolT.from(implicitSymbol("bool"))
      | CharT.from(implicitSymbol("char"))
      | StringT.from(implicitSymbol("string"))

    private lazy val arrayType: Parsley[SynPairElemType] = postfix1(baseType | pairType)(ArrayT.from("[" <~> "]"))

    private lazy val pairType: Parsley[SynType]  = atomic(PairT("pair" ~> "(" ~> pairElemType, "," ~> pairElemType <~ ")"))

    private lazy val pairElemType = baseType
      | arrayType
      | ErasedPairT.from(implicitSymbol("pair"))

    
    // Expressions
    private lazy val expr: Parsley[Expr] =
        precedence(
          intLiter,
          boolLiter,
          pairLiter,
          strLiter,
          charLiter,
          atomic(arrayElem),
          id,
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

    private lazy val program: Parsley[Program] = Program("begin" ~> many(function), stmt <~ "end")
    private lazy val function: Parsley[Fun] = Fun(synType, id, sepBy(parameter, ","), "is" ~> stmt <~ "end")
    private lazy val parameter: Parsley[Parameter] = Parameter(synType, id)

    private lazy val lvalue: Parsley[LValue] = atomic(arrayElem) 
        | id
        | FstPairElem("fst" ~> id)
        | SndPairElem("snd" ~> id)
    private lazy val rvalue: Parsley[RValue] = expr
        | ArrayL("[" ~> sepBy1(expr, ",") <~ "]")
        | PairL("newpair" ~> "(" ~> expr, "," ~> expr <~ ")")
        | FunCall("call" ~> id, "(" ~> sepBy(expr, ",") <~ ")")

    private lazy val stmt: Parsley[Stmt] = Skip.from(implicitSymbol("skip"))
        | VarDeclaration(synType, id, "=" ~> rvalue)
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

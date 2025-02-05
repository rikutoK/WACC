package wacc

import parsley.{Parsley, Result}
import parsley.Parsley.{atomic, many, some, pure}
import parsley.combinator.{sepBy, sepBy1, optionalAs}
import parsley.character.{whitespace}
import parsley.errors.combinator.ErrorMethods

import lexer.implicits.implicitSymbol
import lexer.{char, string, integer, identifier, fully}
import parsley.expr.precedence
import parsley.expr.Ops
import parsley.expr.chain.{postfix1}
import parsley.expr.{InfixL, InfixN, InfixR, Prefix}

import parsley.debug._
import cats.data.NonEmptyList
implicit val profiler: Profiler = new Profiler

object parser {

    private val errorBuilder: WaccErrorBuilder = WaccErrorBuilder()

    def parse(input: String): Result[Error, Program] = parser.parse(input)(using errorBuilder)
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
    
    // extension (fun: Fun) {
    //     def msg(input:String): String = s"Expected a return statement, found $input"

    //     def returningBlock: Seq[String] = {
    //       val builder = Seq.newBuilder[String]
          
    //       def returninBlock(stmts: Stmts): PartialFunction[Stmts, Unit] = stmts.last match {
    //         case If(cond, stmt1, stmt2) => 
    //           returninBlock(stmt1)
    //           returninBlock(stmt2)
    //         case Block(stmts) => returninBlock(stmts)
    //         case Skip() => builder += msg("skip")
    //         case VarDeclaration(_, _, _) => builder += msg("variable declaration")
    //         case Assign(_, _) => builder += msg("assignment")
    //         case Read(_) => builder += msg("read")
    //         case Free(_) => builder += msg("free")
    //         case Exit(_) => builder += msg("exit")
    //         case Print(_, _) => builder += msg("print")
    //         case While(_, _) => builder += msg("while")
    //       }

    //       val Fun(_, _, _, stmts) = fun
    //       returninBlock(stmts)
    //       builder.result()
    //     }
    // }

    private lazy val program: Parsley[Program] = Program("begin" ~> many(atomic(function)), stmts <~ "end")
    private lazy val function: Parsley[Fun] = Fun(synType, id, "(" ~> sepBy(parameter, ",") <~ ")", "is" ~> stmts <~ "end")//.guardAgainst(_.returningBlock)

    private lazy val parameter: Parsley[Parameter] = Parameter(synType, id)

    private lazy val pairElem: Parsley[LValue & RValue] = FstPairElem("fst" ~> id)
        | SndPairElem("snd" ~> id)

    private lazy val lvalue: Parsley[LValue] = atomic(arrayElem) 
        | id
        | pairElem
    private lazy val rvalue: Parsley[RValue] = expr
        | ArrayL("[" ~> optionalAs(sepBy1(expr, ","), Nil) <~ "]")
        | PairL("newpair" ~> "(" ~> expr, "," ~> expr <~ ")")
        | FunCall("call" ~> id, "(" ~> sepBy(expr, ",") <~ ")")
        | pairElem

    private lazy val stmts: Parsley[Stmts] = sepBy1(stmt, ";").map(NonEmptyList.fromListUnsafe(_))
    private lazy val stmt: Parsley[Stmt] = Skip.from(implicitSymbol("skip"))
        | (VarDeclaration(synType, id, "=" ~> rvalue)) //.debug("vardec")
        | (Assign(lvalue, "=" ~> rvalue)) //.debug("assign")
        | (Read("read" ~> lvalue)) //.debug("read")
        | (Free("free" ~> expr)) //.debug("free")
        | (Return("return" ~> expr)) //.debug("return")
        | (Exit("exit" ~> expr)) //.debug("exit")
        | (Print(pure(true), "println" ~> expr)) //.debug("print")
        | (Print(pure(false), "print" ~> expr)) //.debug("println")
        | (If("if" ~> expr, "then" ~> stmts, "else" ~> stmts <~ "fi")) //.debug("if")
        | (While("while" ~> expr, "do" ~> stmts <~ "done")) //.debug("while")
        | ("begin" ~> Block(stmts) <~ "end") //.debug("block")
}

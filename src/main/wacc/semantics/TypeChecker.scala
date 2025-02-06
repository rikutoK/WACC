package wacc.semantics

import wacc.{VanillaError, LineErrorInfo}
import wacc.{syntax}
import collection.mutable
import cats.data.NonEmptyList

sealed trait Constraint

case class Is(semType: SemType) extends Constraint

val Unconstrained: Constraint = Is(?)

val dummyError = SemanticError(
  (8, 8),
  None,
  VanillaError(
    None,
    Set(),
    Set(),
    LineErrorInfo("Dummy Error", Seq("Line 1", "Line 2"), Seq("Line 4", "Line 5"), 0, 1, 20)
  )
)

class TypeCheckerCtx[C](symbolTable: SymbolTable, errs: mutable.Builder[SemanticError, C]) {
    def errors: C = errs.result()

    def typeOf(v: String): SemType = symbolTable.get(v) match {
        case Some((ty, _)) => ty
        case None          => ?
    }

    def error(err: SemanticError) = {
        errs += err
        None
    }
}

extension (semType: SemType)
    def satisfies(c: Constraint)(using ctx: TypeCheckerCtx[?]): Option[SemType] =
        (semType, c) match {
            case (?, Is(refT))   => Some(refT) // refT includes ? type.
            case (inputT, Is(?)) => Some(inputT)
            case (knownT: KnownType, Is(refT)) =>
                if knownT == refT then Some(knownT)
                else ctx.error(dummyError)
            // case (knownT@((IntST | CharST), IsNumeric) => Some(knownT)
            // case (knownT, IsNumeric) => ctx.error(dummyError)
        }

object TypeChecker {
    def typeCheck(
        ast: syntax.Program,
        symbolTable: SymbolTable
    ): Either[NonEmptyList[SemanticError], Program] = {
        given ctx: TypeCheckerCtx[List[SemanticError]] =
            TypeCheckerCtx(symbolTable, List.newBuilder)
        val syntax.Program(fs, main) = ast
        val funC = fs.map(check)
        val mainC = main.map(check)
        ctx.errors match {
            case err :: errs => Left(NonEmptyList(err, errs))
            case Nil         => Right(Program(funC, mainC)(ast.pos))
        }
    }

    def check(fun: syntax.Fun)(using ctx: TypeCheckerCtx[?]): Fun = fun match {
        case syntax.Fun(retT, name, params, body) => ???
    }

    def check(stmt: syntax.Stmt)(using ctx: TypeCheckerCtx[?]): Stmt = stmt match {
        case asn @ syntax.Assign(targ, value) =>
            val (targT, targC) = check(targ, Unconstrained)
            val (_, valC) = check(value, Is(targT.getOrElse(?)))
            Assign(targC, valC)(asn.pos)
        case skp @ syntax.Skip() => Skip()(skp.pos)
        case vdec @ syntax.VarDeclaration(varT, id, rVal) =>
            id.v match {
                case v: syntax.QualifiedName =>
                    val idT = ctx.typeOf(v.name)
                    val (_, rValC) = check(rVal, Is(idT))
                    VarDeclaration(idT, Id(v.name, idT)(id.pos), rValC)(vdec.pos)
                case _ => ??? // Should not be reached.
            }

        // case expr @ syntax.Id(v: syntax.QualifiedName) =>
        // val idT = ctx.typeOf(v.name)
        // (idT.satisfies(c), Id(v.name, idT)(expr.pos))
        // VarDeclaration()
        case syntax.Read(_)     => ???
        case syntax.Free(_)     => ???
        case syntax.Return(_)   => ???
        case syntax.Exit(_)     => ???
        case syntax.Print(_, _) => ???
        case syntax.If(_, _, _) => ???
        case syntax.While(_, _) => ???
        case syntax.Block(_)    => ???
        // case fun: wacc.syntax.Fun => ???
        // case
    }

    def check(lVal: syntax.LValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], LValue) = lVal match {
        case expr @ syntax.Id(v) =>
            v match {
                case v: syntax.QualifiedName =>
                    val idT = ctx.typeOf(v.name)
                    (idT.satisfies(c), Id(v.name, idT)(expr.pos))
                case _ => ??? // Should not be reached.
            }
        case wacc.syntax.FstPairElem(_)  => ???
        case wacc.syntax.SndPairElem(_)  => ???
        case wacc.syntax.ArrayElem(_, _) => ???
    }

    def check(rVal: syntax.RValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], RValue) = rVal match {
        case expr: syntax.Expr          => check(expr, c)
        case wacc.syntax.FunCall(_, _)  => ???
        case wacc.syntax.FstPairElem(_) => ???
        case wacc.syntax.SndPairElem(_) => ???
        case wacc.syntax.ArrayL(_)      => ???
        case wacc.syntax.PairL(_, _)    => ???
    }

    def check(e: syntax.Expr, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = e match {
        case expr: syntax.UnOpApp     => check(expr, c)
        case expr: syntax.BinOpApp    => check(expr, c)
        case expr @ syntax.IntL(v)    => (IntST.satisfies(c), IntL(v)(expr.pos))
        case expr @ syntax.BoolL(v)   => (BoolST.satisfies(c), BoolL(v)(expr.pos))
        case expr @ syntax.CharL(v)   => (CharST.satisfies(c), CharL(v)(expr.pos))
        case expr @ syntax.StringL(v) => (StringST.satisfies(c), StringL(v)(expr.pos))
        case expr: syntax.PairL       => ???
        case expr @ syntax.Id(v) =>
            v match {
                case v: syntax.QualifiedName =>
                    val idT = ctx.typeOf(v.name)
                    (idT.satisfies(c), Id(v.name, idT)(expr.pos))
                case _ => ??? // Should not be reached.
            }
        // case expr@syntax.ArrayElem(ref, idx) =>
        // val (arrT, arrC) = check(ref: syntax.Expr, Is(ArrayST(?)))
        // val (_, idxC) = check(idx: syntax.Expr, Is(IntST)) // fetch the array type from ref
        case wacc.syntax.ArrayElem(_, _) => ???

        case wacc.syntax.NullPair() => ???
    }

    def check(e: syntax.UnOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = {
        ???
    }

    def check(e: syntax.BinOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = e match {
        case expr @ syntax.Add(arg1, arg2) => checkBinOp(arg1, arg2, c, Add(_, _, _)(expr.pos))
        case expr @ syntax.Mul(arg1, arg2) => checkBinOp(arg1, arg2, c, Mul(_, _, _)(expr.pos))
        case expr @ syntax.Div(arg1, arg2) => checkBinOp(arg1, arg2, c, Div(_, _, _)(expr.pos))
        case expr @ syntax.Mod(arg1, arg2) => checkBinOp(arg1, arg2, c, Mod(_, _, _)(expr.pos))
        case expr @ syntax.Sub(arg1, arg2) => checkBinOp(arg1, arg2, c, Sub(_, _, _)(expr.pos))
        case expr @ syntax.Gt(_, _)        => ???
        case expr @ syntax.Geq(_, _)       => ???
        case expr @ syntax.Lt(_, _)        => ???
        case expr @ syntax.Leq(_, _)       => ???
        case expr @ syntax.Eq(_, _)        => ???
        case expr @ syntax.Neq(_, _)       => ???
        case expr @ syntax.And(_, _)       => ???
        case expr @ syntax.Or(_, _)        => ???
    }

    def checkBinOp(
        x: syntax.Expr,
        y: syntax.Expr,
        c: Constraint,
        build: (Expr, Expr, SemType) => Expr
    )(using ctx: TypeCheckerCtx[?]): (Option[SemType], Expr) = {
        ???
        // val (lhsT, xC) = check(x, IsNumeric)
        // val (rhsT, yC) = check(y, lhsT.fold(IsNumeric)(Is(_)))
        // val overallT = mostSpecific(lhsT, rhsT)
        // (overallT.satisfies(c), build(xC, yC, overallT))
    }

// def check(ref: Expr.Ref, c: Constraint)(using ctx: TypeCheckerCtx[?]): (Option[SemType], TypedExpr) = e match {
//     case Expr.Str(s) => ???
// }

    def mostSpecific(t1: Option[SemType], t2: Option[SemType]): SemType = (t1, t2) match {
        case (Some(?), Some(t)) => t
        case (Some(t), _)       => t
        case (None, t)          => t.getOrElse(?)
    }

// enum Constraint {
//     case Is(refType: SemType)
//     case IsNumeric
// }

// case object Unconstrained extends Is(?)

// case object extends Is
// case object IsNumeric extends Constraint { val isType = IntST }
// case object IsArray extends Constraint { val isType = ArrayST(?) }

}

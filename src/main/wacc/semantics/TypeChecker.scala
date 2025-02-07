package wacc.semantics

import wacc.{VanillaError, LineErrorInfo}
import wacc.{syntax}
// import wacc.syntax.{LValue, RValue, Program, Id, Parameter, Stmt, Stmts}
import collection.mutable
import cats.data.NonEmptyList
import wacc.syntax.QualifiedName
import wacc.semantics.TypeChecker.Constraint
import scala.collection.mutable.ListBuffer
// import scala.collection.immutable.Stream.Cons

object TypeChecker {
    sealed trait Constraint

    case class Is(semType: SemType) extends Constraint
    case object IsReadable extends Constraint
    case object IsFreeable extends Constraint

    val Unconstrained: Constraint = Is(?)
    val IsArray: Constraint = Is(ArrayST(?))
    val IsPair: Constraint  = Is(PairST(?, ?))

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

    class TypeCheckerCtx[C](
        functionTable: FunctionTable,
        symbolTable: SymbolTable,
        errs: mutable.Builder[SemanticError, C]
    ) {
        def errors: C = errs.result()

        def typeOf(v: String): SemType = symbolTable.get(v).map(_._1).getOrElse(?)

        def typeSigOf(v: String): (SemType, List[SemType]) = functionTable.getOrElse(v, (?, List()))

        var currentFun: Option[String] = None
        def setCurrentFun(v: Option[String]) = { currentFun = v }
        def getCurrentFun(): Option[String] = currentFun

        def error(err: SemanticError) = {
            errs += err
            None
        }
    }

    def typeCheck(
        ast: syntax.Program,
        functionTable: FunctionTable,
        symbolTable: SymbolTable
    ): Either[NonEmptyList[SemanticError], Program] = {
        given ctx: TypeCheckerCtx[List[SemanticError]] =
            TypeCheckerCtx(functionTable, symbolTable, List.newBuilder)
        val syntax.Program(fs, main) = ast
        val funC: List[Fun] = fs.map(check)
        val mainC: Stmts = main.map(check)
        ctx.errors match {
            case err :: errs => Left(NonEmptyList(err, errs))
            case Nil         => Right(Program(funC, mainC)(ast.pos))
        }
    }

    def check(fun: syntax.Fun)(using ctx: TypeCheckerCtx[?]): Fun = 
        val syntax.Fun(_, id@syntax.Id(QualifiedName(name)), params, body) = fun: @unchecked
        val (retT, _) = ctx.typeSigOf(name)
        ctx.setCurrentFun(Some(name))
        val funBody = body.map(check(_))
        ctx.setCurrentFun(None)
        Fun(retT, Id(name, ?)(id.pos), params.map(check(_)), funBody)(fun.pos)

    def check(param: syntax.Parameter)(using ctx: TypeCheckerCtx[?]): Parameter =
        val syntax.Parameter(_, id@syntax.Id(QualifiedName(name))) = param: @unchecked
        Parameter(ctx.typeOf(name), Id(name, ?)(id.pos))(param.pos)

    def check(stmt: syntax.Stmt)(using ctx: TypeCheckerCtx[?]): Stmt = stmt match {
        case syntax.Skip() => Skip()(stmt.pos)
        case syntax.Assign(targ, value) =>
            val (targT, targC) = check(targ, Unconstrained)
            val (_, valC) = check(value, Is(targT.getOrElse(?))) // target type inference failed.
            Assign(targC, valC)(stmt.pos)

        case syntax.VarDeclaration(_, id, rVal) =>
            val syntax.Id(QualifiedName(name)) = id: @unchecked
            val idT = ctx.typeOf(name)
            println(s"semType: $idT")
            val (_, rValC) = check(rVal, Is(idT))
            VarDeclaration(idT, Id(name, idT)(id.pos), rValC)(stmt.pos)
        case syntax.Read(expr) =>
            val (_, exprC) = check(expr, IsReadable)
            Read(exprC)(stmt.pos)
        case syntax.Free(expr) =>
            val (_, exprC) = check(expr, IsFreeable)
            Free(exprC)(stmt.pos)
        case syntax.Return(expr) =>
            ctx.getCurrentFun() match {
                case Some(fName) =>
                    val (retT, _) = ctx.typeSigOf(fName)
                    val (_, exprC) = check(expr, Is(retT))
                    Return(exprC)(stmt.pos)
                case None =>
                    throw new AssertionError( //TODO
                      "Should not be reached"
                    ) // parser should catch returning blocks.
                // ctx.error(dummyError)
                // val (exprT, exprC) = check(expr, Unconstrained)
                // Return(exprC)(s.pos)
            }
        case syntax.Exit(code) =>
            val (_, codeC) = check(code, Is(IntST))
            Exit(codeC)(stmt.pos)
        case syntax.Print(ln, expr) =>
            val (_, exprC) = check(expr, Unconstrained)
            Print(ln, exprC)(stmt.pos)
        case syntax.If(cond, thenB, elseB) =>
            val (_, condC) = check(cond, Is(BoolST))
            If(condC, thenB.map(check(_)), elseB.map(check(_)))(stmt.pos)
        case syntax.While(cond, body) =>
            val (_, condC) = check(cond, Is(BoolST))
            While(condC, body.map(check(_)))(stmt.pos)
        case syntax.Block(stmts) =>
            Block(stmts.map(check(_)))(stmt.pos)
    }

    def check(id: syntax.Id, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Id) = {
        val syntax.Id(QualifiedName(name)) = id: @unchecked
        val idT = ctx.typeOf(name)
        
        println(s"idT: $idT")
        val ty = idT.satisfies(c)
        (ty, Id(name, ty.getOrElse(?))(id.pos))
    }

    def check(arrElem: syntax.ArrayElem, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], ArrayElem) = {
        val syntax.ArrayElem(ref, idx) = arrElem
        val (refT, refC) = check(ref, IsArray)
        println(s"ArrayElemType: $refT")

        val (ty, indices) = idx.foldLeft((refT, ListBuffer[Expr]()))((acc, expr) =>
            val (arrayT, list) = acc
            val (exprT, exprC) = check(expr, Is(IntST))
            val elemT = arrayT match {
                case Some(ArrayST(elemT)) => Some(elemT)
                case Some(_)              => ctx.error(???)
                case None                 => None
            }
            list += exprC
            (elemT, list)
        )

        val arrT = ty.getOrElse(?).satisfies(c)
        (arrT, ArrayElem(refC, indices.toList, arrT.getOrElse(?))(arrElem.pos))
    }

    def check(lVal: syntax.LValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], LValue) = lVal match {
        case id: syntax.Id => check(id: syntax.Id, c)
        case syntax.FstPairElem(v) =>
            val (ty, pairC) = check(v, IsPair)
            val elemTy =  ty match {
                case Some(PairST(elemTy, _)) => elemTy
                case None => ?
            }
            val lvalT =  elemTy.satisfies(c)
            (lvalT, FstPairElem(pairC, lvalT.getOrElse(?))(lVal.pos))
        case syntax.SndPairElem(v) =>
            val (ty, pairC) = check(v, IsPair)
            val elemTy = ty match {
                case Some(PairST(_, elemTy)) => elemTy
                case None => ?
            }
            val lvalT = elemTy.satisfies(c)
            (lvalT, SndPairElem(pairC, lvalT.getOrElse(?))(lVal.pos))
        case arrElem: syntax.ArrayElem => check(arrElem, c)
            // val overallT = idx.foldLeft(?)((acc, expr) =>
            //         val (exprT, exprC) = check(expr, Is(acc))
            //         mostSpecific(Some(acc), exprT)
            //     )
            // println(s"OverallType: $refT")
            // (ArrayST(overallT).satisfies(c),
            //  ArrayElem(refC, idx.map(check(_, Is(overallT))._2), overallT)(lVal.pos))
    }

    def check(rVal: syntax.RValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], RValue) = rVal match {
        case e: syntax.Expr => check(e: syntax.Expr, c)
        case e @ syntax.ArrayL(exprs) =>
            val overallT = exprs.foldLeft(? : SemType)((acc, expr) =>
                    val (exprT, exprC) = check(expr, Is(acc))
                    mostSpecific(Some(acc), exprT)
                )
            (overallT.satisfies(c), ArrayL(exprs.map(check(_, Is(overallT))._2), overallT)(e.pos))
        case e @ syntax.PairL(v1, v2) =>
            val (v1T, v1C) = check(v1: syntax.Expr, c)
            val (v2T, v2C) = check(v2: syntax.Expr, c)
            val overallV1T = mostSpecific(v1T, Some(?))
            val overallV2T = mostSpecific(v2T, Some(?))
            (
              PairST(overallV1T, overallV2T).satisfies(c),
              PairL(v1C, v2C, PairST(overallV1T, overallV2T))(e.pos)
            )
        case e @ syntax.FstPairElem(v) =>
            val (vT, vC) = check(v: syntax.LValue, c)
            val overallT = mostSpecific(vT, Some(?))
            (overallT.satisfies(c), FstPairElem(vC, overallT)(e.pos))
        case e @ syntax.SndPairElem(v) =>
            val (vT, vC) = check(v: syntax.LValue, c)
            val overallT = mostSpecific(vT, Some(?))
            (overallT.satisfies(c), SndPairElem(vC, overallT)(e.pos))
        case e @ syntax.FunCall(fName, args) =>
            // val (name, nameT) = check(fName, c)
            fName.v match {
                case syntax.QualifiedName(name) =>
                    val (retT, paramsT) = ctx.typeSigOf(name)
                    if args.length == paramsT.length then
                        val argParamT = args.zip(paramsT)
                        (
                          retT.satisfies(c),
                          FunCall(
                            Id(name, retT)(fName.pos),
                            argParamT.map { case (arg, paramT) => check(arg, Is(paramT))._2 },
                            retT
                          )(e.pos)
                        )
                    else
                        val argParamT = paramsT.padTo(args.length, ?).zip(args)
                        println(
                          s"Arity Mismatch. Expected ${paramsT.length} arguments, got ${args.length}"
                        )
                        (
                          ctx.error(dummyError),
                          FunCall(
                            Id(name, retT)(fName.pos),
                            argParamT.map { case (paramT, arg) => check(arg, Is(paramT))._2 },
                            retT
                          )(e.pos)
                        )
                case _ => throw new AssertionError("Should not be reached")
            }
    }

    def check(expr: syntax.Expr, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        case e: syntax.UnOpApp  => check(e: syntax.UnOpApp, c)
        case e: syntax.BinOpApp => check(e: syntax.BinOpApp, c)
        case syntax.IntL(v)     => (IntST.satisfies(c), IntL(v)(expr.pos))
        case syntax.BoolL(v)    => (BoolST.satisfies(c), BoolL(v)(expr.pos))
        case syntax.CharL(v)    => (CharST.satisfies(c), CharL(v)(expr.pos))
        case syntax.StringL(v)  => (StringST.satisfies(c), StringL(v)(expr.pos))
        case e: syntax.Id       => check(e, c)
        case arrElem: syntax.ArrayElem => check(arrElem, c)
        case syntax.NullPair() => 
            val pairT = PairST(?, ?).satisfies(c)
            (pairT, NullPair(pairT.getOrElse(?))(expr.pos))
    }

    def check(expr: syntax.UnOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        case syntax.Not(arg) => checkUnOp(arg, c, Is(BoolST), BoolST, Not(_, _)(expr.pos))
        case syntax.Neg(arg) => checkUnOp(arg, c, Is(IntST), IntST, Neg(_, _)(expr.pos))
        case syntax.Len(arg) => checkUnOp(arg, c, IsArray, IntST, Len(_, _)(expr.pos))
        case syntax.Ord(arg) => checkUnOp(arg, c, Is(CharST), IntST, Ord(_, _)(expr.pos))
        case syntax.Chr(arg) => checkUnOp(arg, c, Is(IntST), CharST, Chr(_, _)(expr.pos))
    }

    def check(expr: syntax.BinOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        case syntax.Add(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, Add(_, _, _)(expr.pos))
        case syntax.Mul(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, Mul(_, _, _)(expr.pos))
        case syntax.Div(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, Div(_, _, _)(expr.pos))
        case syntax.Mod(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, Mod(_, _, _)(expr.pos))
        case syntax.Sub(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, Sub(_, _, _)(expr.pos))

        case syntax.Gt(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, Gt(_, _, _)(expr.pos))
        case syntax.Geq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, Geq(_, _, _)(expr.pos))
        case syntax.Lt(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, Lt(_, _, _)(expr.pos))
        case syntax.Leq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, Leq(_, _, _)(expr.pos))
        case syntax.And(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, And(_, _, _)(expr.pos))
        case syntax.Or(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, Or(_, _, _)(expr.pos))

        // TODO: needs to accept int, char, bool and referential equality for string, r[] and pairs
        case syntax.Eq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(?), BoolST, Eq(_, _, _)(expr.pos))
        case syntax.Neq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(?), BoolST, Neq(_, _, _)(expr.pos))
    }

    def checkBinOp(
        x: syntax.Expr,
        y: syntax.Expr,
        c: Constraint,
        argCst: Constraint,
        resultT: SemType,
        build: (Expr, Expr, SemType) => Expr
    )(using ctx: TypeCheckerCtx[?]): (Option[SemType], Expr) = {
        val (lhsT, xC) = check(x, argCst)
        val (rhsT, yC) = check(y, lhsT.fold(argCst)(Is(_)))
        (resultT.satisfies(c), build(xC, yC, resultT))
    }

    def checkUnOp(
        x: syntax.Expr,
        c: Constraint,
        argCst: Constraint,
        resultT: SemType,
        build: (Expr, SemType) => Expr
    )(using ctx: TypeCheckerCtx[?]): (Option[SemType], Expr) = {
        println(s"$x, $argCst")
        val (argT, xC) = check(x, argCst)
        println(s"$argT, $xC")
        val overallT = argT.getOrElse(?)
        (resultT.satisfies(c), build(xC, overallT))
    }

    def mostSpecific(t1: Option[SemType], t2: Option[SemType]): SemType = (t1, t2) match {
        case (Some(?), Some(t)) => t
        case (Some(t), _)       => t
        case (None, t)          => t.getOrElse(?)
    }

    extension (semType: SemType)
        def conforms(c: Constraint)(using ctx: TypeCheckerCtx[?]): Option[SemType] = 
            (semType, c) match
                case (ArrayST(CharST), Is(StringST)) => Some(StringST)
                case (semType, c) => semType.satisfies(c)
            

        def satisfies(c: Constraint)(using ctx: TypeCheckerCtx[?]): Option[SemType] =
            (semType, c) match {
                case (?, Is(refT)) => Some(refT) // refT includes ? type.
                case (?, _) => Some(?)
                case (inputT, Is(?)) => Some(inputT)
                case (ArrayST(elemT1), Is(ArrayST(elemT2))) =>
                    Some(ArrayST(elemT1.satisfies(Is(elemT2)).getOrElse(?)))
                case (knownT@ArrayST(_), _) =>
                    println(s"Unexpected type $knownT")
                    ctx.error(dummyError)
                case (PairST(fst1, snd1), Is(PairST(fst2, snd2))) =>
                    Some(
                        PairST(
                            fst1.satisfies(Is(fst2)).getOrElse(?),
                            snd1.satisfies(Is(snd2)).getOrElse(?)
                        )
                    )
                case (knownT@PairST(_, _), _) =>
                    println(s"Unexpected type $knownT")
                    ctx.error(dummyError)
                case (knownT: KnownType, Is(refT)) =>
                    if knownT == refT then Some(knownT)
                    else
                        println(s"expected $refT, got $knownT")
                        ctx.error(dummyError)
                case (knownT @ (IntST | CharST), IsReadable) => Some(knownT)
                case (knownT, IsReadable) =>
                    println(s"$knownT is not a readable Type")
                    ctx.error(dummyError)
                case (knownT @ (PairST(_, _) | ArrayST(_)), IsFreeable) => Some(knownT)
                case (knownT, IsFreeable) =>
                    println(s"$knownT is not a freeable Type")
                    ctx.error(dummyError)
            }

}

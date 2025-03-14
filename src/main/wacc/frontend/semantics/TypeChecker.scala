package wacc.frontend.semantics

import scala.collection.mutable.ListBuffer
import collection.mutable
import cats.data.NonEmptyList

import wacc.ErrorRaw
import wacc.frontend.{syntax}
import wacc.frontend.syntax.QualifiedName

object TypeChecker {
    sealed trait Constraint

    case class Is(semType: SemType) extends Constraint
    case object IsReadAndComparable extends Constraint
    case object IsFreeable extends Constraint

    val Unconstrained: Constraint = Is(?)
    val IsArray: Constraint = Is(ArrayST(?))
    val IsPair: Constraint = Is(PairST(?, ?))

    class TypeCheckerCtx[C](
        functionTable: FunctionTable,
        symbolTable: SymbolTable,
        errs: mutable.Builder[SemanticError, C]
    ) {
        def errors: C = errs.result()

        def typeOf(v: String): SemType = symbolTable.get(v).map(_._1).getOrElse(?)

        def typeSigOf(
            f: String,
            pos: (Int, Int)
        ): (SemType, List[SemType]) =
            functionTable.get(f) match {
                case Some(v) => v
                case None =>
                    error(
                      SemanticError(
                        pos,
                        None,
                        Set(),
                        Set(
                          "this id has not been declared as a function.\nfunctions must be declared before invocation"
                        )
                      )
                    )
                    (?, List())
            }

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
        val syntax.Program(_, fs, main) = ast
        val funC: List[GeneralFun] = fs.map(checkFun)
        val mainC: Stmts = main.map(checkStmt)
        ctx.errors match {
            case err :: errs => Left(NonEmptyList(err, errs))
            case Nil         => Right(Program(funC, mainC)(ast.pos))
        }
    }

    def checkFun(fun: syntax.GeneralFun)(using ctx: TypeCheckerCtx[?]): GeneralFun =

        val (insideFunction, isPublic, id, name, params, body, pos) = (fun: @unchecked) match {
            case func @ syntax.Fun(iP, _, id @ syntax.Id(QualifiedName(name)), p, b) =>
                (true, iP, id, name, p, b, func.pos)
            case func @ syntax.ExternalFun(_, id @ syntax.Id(QualifiedName(name)), p, b) =>
                (false, false, id, name, p, b, func.pos)
        }

        val (retT, _) = ctx.typeSigOf(name, pos)
        ctx.setCurrentFun(Some(name))
        val funBody = body.map(checkStmt(_))
        ctx.setCurrentFun(None)

        if (insideFunction) {
            Fun(isPublic, retT, Id(name, ?)(id.pos), params.map(checkParam(_)), funBody)(pos)
        } else {
            ExternalFun(retT, Id(name, ?)(id.pos), params.map(checkParam(_)), funBody)(pos)
        }

    def checkParam(param: syntax.Parameter)(using ctx: TypeCheckerCtx[?]): Parameter =
        val syntax.Parameter(_, id @ syntax.Id(QualifiedName(name))) = param: @unchecked
        Parameter(ctx.typeOf(name), Id(name, ?)(id.pos))(param.pos)

    def checkStmt(stmt: syntax.Stmt)(using ctx: TypeCheckerCtx[?]): Stmt = stmt match {
        case syntax.Skip() => Skip()(stmt.pos)
        case syntax.Assign(targ, value) =>
            val (targT, targC) = checkLVal(targ, Unconstrained)
            val (valT, valC) =
                checkRVal(value, Is(targT.getOrElse(?))) // target type inference failed.
            (targT.getOrElse(?), valT.getOrElse(?)) match {
                case (?, ?) =>
                    ctx.error(
                      SemanticError(
                        stmt.pos,
                        Some(ErrorRaw("type inference failure")),
                        Set(),
                        Set("LHS or RHS of assignment must have known type")
                      )
                    )
                case _ =>
            }
            Assign(targC, valC)(stmt.pos)

        case syntax.VarDeclaration(_, id, rVal) =>
            val syntax.Id(QualifiedName(name)) = id: @unchecked
            val idT = ctx.typeOf(name)
            val (_, rValC) = checkRVal(rVal, Is(idT))
            VarDeclaration(idT, Id(name, idT)(id.pos), rValC)(stmt.pos)
        case syntax.Read(expr) =>
            val (exprT, exprC) = checkLVal(expr, IsReadAndComparable)
            val readT = exprT.getOrElse(?)
            readT match {
                case CharST | IntST =>
                case _ =>
                    ctx.error(
                      SemanticError(
                        (stmt.pos),
                        None,
                        Set(),
                        Set("Read can only have Char or Int as input.")
                      )
                    )
            }
            Read(exprC)(stmt.pos)
        case syntax.Free(expr) =>
            val (_, exprC) = checkExpr(expr, IsFreeable)
            Free(exprC)(stmt.pos)
        case syntax.Return(expr) =>
            ctx.getCurrentFun() match {
                case Some(fName) =>
                    val (retT, _) = ctx.typeSigOf(fName, stmt.pos)
                    val (_, exprC) = checkExpr(expr, Is(retT))
                    Return(exprC)(stmt.pos)
                case None =>
                    ctx.error(
                      SemanticError(
                        expr.pos,
                        Some(ErrorRaw("return")),
                        Set(
                          ErrorRaw("statement")
                        ),
                        Set("trying to return from a non function block")
                      )
                    )
                    val (_, exprC) = checkExpr(expr, Unconstrained)
                    Return(exprC)(expr.pos)
            }
        case syntax.Exit(code) =>
            val (_, codeC) = checkExpr(code, Is(IntST))
            Exit(codeC)(stmt.pos)
        case syntax.Print(ln, expr) =>
            val (_, exprC) = checkExpr(expr, Unconstrained)
            Print(ln, exprC)(stmt.pos)
        case syntax.If(cond, thenB, elseB) =>
            val (_, condC) = checkExpr(cond, Is(BoolST))
            If(condC, thenB.map(checkStmt(_)), elseB.map(checkStmt(_)))(stmt.pos)
        case syntax.While(cond, body) =>
            val (_, condC) = checkExpr(cond, Is(BoolST))
            While(condC, body.map(checkStmt(_)))(stmt.pos)
        case syntax.Block(stmts) =>
            Block(stmts.map(checkStmt(_)))(stmt.pos)
    }

    def checkId(id: syntax.Id, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Id) = {
        val syntax.Id(QualifiedName(name)) = id: @unchecked
        val idT = ctx.typeOf(name)

        val ty = idT.conforms(c, id.pos)
        (ty, Id(name, ty.getOrElse(?))(id.pos))
    }

    def checkArrElem(arrElem: syntax.ArrayElem, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], ArrayElem) = {
        val syntax.ArrayElem(ref, idx) = arrElem
        val (refT, refC) = checkId(ref, IsArray)

        val (ty, indices) = idx.foldLeft((refT, ListBuffer[Expr]()))((acc, expr) =>
            val (arrayT, list) = acc
            val (exprT, exprC) = checkExpr(expr, Is(IntST))
            val elemT = arrayT match {
                case Some(ArrayST(elemT)) => Some(elemT)
                case Some(_) =>
                    ctx.error(
                      SemanticError(
                        expr.pos,
                        Some(ErrorRaw(s"$exprT element")),
                        Set(
                          ErrorRaw(s"$arrayT element")
                        ),
                        Set(s"arrays can only store one type")
                      )
                    )
                case None => None
            }
            list += exprC
            (elemT, list)
        )

        val arrT = ty.getOrElse(?).conforms(c, arrElem.pos)
        (arrT, ArrayElem(refC, indices.toList, arrT.getOrElse(?))(arrElem.pos))
    }

    def checkFstPairElem(pairElem: syntax.FstPairElem, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], FstPairElem) = {
        val syntax.FstPairElem(lval) = pairElem
        val (ty, pairC) = checkLVal(lval, IsPair)
        val elemTy = (ty: @unchecked) match {
            case Some(PairST(elemTy, _)) => elemTy
            case None                    => ?
        }
        val lvalT = elemTy.conforms(c, pairElem.pos)

        (lvalT, FstPairElem(pairC, lvalT.getOrElse(?))(pairElem.pos))
    }

    def checkSndPairElem(pairElem: syntax.SndPairElem, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], SndPairElem) = {
        val syntax.SndPairElem(lval) = pairElem
        val (ty, pairC) = checkLVal(lval, IsPair)
        val elemTy = (ty: @unchecked) match {
            case Some(PairST(_, elemTy)) => elemTy
            case None                    => ?
        }
        val lvalT = elemTy.conforms(c, pairElem.pos)
        (lvalT, SndPairElem(pairC, lvalT.getOrElse(?))(pairElem.pos))
    }

    def checkLVal(lVal: syntax.LValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], LValue) = lVal match {
        case id: syntax.Id                => checkId(id: syntax.Id, c)
        case pairElem: syntax.FstPairElem => checkFstPairElem(pairElem, c)
        case pairElem: syntax.SndPairElem => checkSndPairElem(pairElem, c)
        case arrElem: syntax.ArrayElem    => checkArrElem(arrElem, c)
    }

    def checkRVal(rVal: syntax.RValue, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], RValue) = (rVal: @unchecked) match {
        case e: syntax.Expr => checkExpr(e, c)
        case syntax.ArrayL(exprs) =>
            if (exprs.isEmpty) {
                val ty: Option[SemType] = c match {
                    case Is(arrT @ ArrayST(_)) => Some(arrT)
                    case Is(StringST)          => Some(StringST)
                    case Is(?)                 => Some(ArrayST(?))
                    case _ =>
                        ctx.error(
                          SemanticError(
                            rVal.pos,
                            Some(ErrorRaw(s"array")),
                            Set(),
                            Set(s"check type before assignment.")
                          )
                        )
                }
                (ty, ArrayL(List(), ty.getOrElse(ArrayST(?)))(rVal.pos))
            } else {
                c match {
                    case Is(arrT @ ArrayST(elemT)) =>
                        val es = exprs.map(expr =>
                            val (exprT, exprC) = checkExpr(expr, Unconstrained)
                            exprT.getOrElse(?).conforms(Is(elemT), expr.pos)
                            exprC
                        )
                        (Some(arrT), ArrayL(es, arrT)(rVal.pos))
                    case c @ (Is(StringST) | Is(?)) =>
                        val (lca, es) =
                            exprs.foldLeft[(SemType, ListBuffer[Expr])]((?, ListBuffer()))(
                              (acc, expr) =>
                                  val (lca, es) = acc
                                  val (exprT, exprC) = checkExpr(expr, Is(lca))
                                  es += exprC
                                  (exprT.getOrElse(?), es)
                            )

                        val ty = ArrayST(lca).conforms(c, rVal.pos)
                        (ty, ArrayL(es.toList, ty.getOrElse(ArrayST(?)))(rVal.pos))
                    case _ =>
                        val es = exprs.map(checkExpr(_, Unconstrained)._2)
                        (
                          ctx.error(
                            SemanticError(
                              rVal.pos,
                              Some(ErrorRaw(s"array")),
                              Set(),
                              Set(s"check type before assignment.")
                            )
                          ),
                          ArrayL(es, ArrayST(?))(rVal.pos)
                        )

                }
            }
        case syntax.ArraySL(s) =>
            c match {
                case Is(semType) =>
                    semType match {
                        case ? =>
                            ctx.error(
                              SemanticError(
                                rVal.pos,
                                Some(ErrorRaw(s"type")),
                                Set(),
                                Set(s"make sure variable has a well-defined type.")
                              )
                            )
                            val (_, res) = checkExpr(s, Is(IntST))
                            (None, ArraySL(res, ?)(rVal.pos))
                        case _ =>
                            val (_, res) = checkExpr(s, Is(IntST))
                            (Some(semType), ArraySL(res, semType)(rVal.pos))
                    }
                case _ => throw new MatchError("Unmatched case in checkRVal")
            }
        case syntax.PairL(e1, e2) =>
            val (e1T, e1C) = checkExpr(e1, Unconstrained)
            val (e2T, e2C) = checkExpr(e2, Unconstrained)
            val pairT = PairST(e1T.getOrElse(?), e2T.getOrElse(?)).satisfies(c, rVal.pos)
            (pairT, PairL(e1C, e2C, pairT.getOrElse(?))(rVal.pos))
        case pairElem: syntax.FstPairElem => checkFstPairElem(pairElem, c)
        case pairElem: syntax.SndPairElem => checkSndPairElem(pairElem, c)
        case syntax.FunCall(id @ syntax.Id(QualifiedName(name)), args) =>
            val (retT, paramsT) = ctx.typeSigOf(name, id.pos)
            if args.length == paramsT.length then
                val argParamT = args.zip(paramsT)
                val ty = retT.conforms(c, id.pos)
                (
                  ty,
                  FunCall(
                    Id(name, ?)(id.pos),
                    argParamT.map((arg, paramT) => checkExpr(arg, Is(paramT))._2),
                    ty.getOrElse(?)
                  )(rVal.pos)
                )
            else
                val argParamT = paramsT.padTo(args.length, ?).zip(args)
                ctx.error(
                  SemanticError(
                    (rVal.pos),
                    Some(ErrorRaw(s"argument length of ${args.length}")),
                    Set(
                      ErrorRaw(s"${paramsT.length} arguments ")
                    ),
                    Set(s"Arity Mismatch.")
                  )
                )
                val ty = retT.conforms(c, rVal.pos)
                (
                  ty,
                  FunCall(
                    Id(name, ?)(rVal.pos),
                    argParamT.map((paramT, arg) => checkExpr(arg, Is(paramT))._2),
                    ty.getOrElse(?)
                  )(rVal.pos)
                )
    }

    def checkExpr(expr: syntax.Expr, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        case e: syntax.UnOpApp         => checkUnOpApp(e: syntax.UnOpApp, c)
        case e: syntax.BinOpApp        => checkBinOpApp(e: syntax.BinOpApp, c)
        case syntax.IntL(v)            => (IntST.satisfies(c, expr.pos), IntL(v)(expr.pos))
        case syntax.BoolL(v)           => (BoolST.satisfies(c, expr.pos), BoolL(v)(expr.pos))
        case syntax.CharL(v)           => (CharST.satisfies(c, expr.pos), CharL(v)(expr.pos))
        case syntax.StringL(v)         => (StringST.satisfies(c, expr.pos), StringL(v)(expr.pos))
        case e: syntax.Id              => checkId(e, c)
        case arrElem: syntax.ArrayElem => checkArrElem(arrElem, c)
        case syntax.NullPair() =>
            val pairT = PairST(?, ?).satisfies(c, expr.pos)
            (pairT, NullPair(pairT.getOrElse(?))(expr.pos))
    }

    def checkUnOpApp(expr: syntax.UnOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        case syntax.Not(arg) => checkUnOp(arg, c, Is(BoolST), BoolST, Not(_, _)(expr.pos))
        case syntax.Neg(arg) => checkUnOp(arg, c, Is(IntST), IntST, Neg(_, _)(expr.pos))
        case syntax.Len(arg) => checkUnOp(arg, c, IsArray, IntST, Len(_, _)(expr.pos))
        case syntax.Ord(arg) => checkUnOp(arg, c, Is(CharST), IntST, Ord(_, _)(expr.pos))
        case syntax.Chr(arg) => checkUnOp(arg, c, Is(IntST), CharST, Chr(_, _)(expr.pos))
    }

    def checkBinOpApp(expr: syntax.BinOpApp, c: Constraint)(using
        ctx: TypeCheckerCtx[?]
    ): (Option[SemType], Expr) = expr match {
        // Mathematical operators take int
        case syntax.Add(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, expr.pos, Add(_, _, _)(expr.pos))
        case syntax.Mul(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, expr.pos, Mul(_, _, _)(expr.pos))
        case syntax.Div(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, expr.pos, Div(_, _, _)(expr.pos))
        case syntax.Mod(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, expr.pos, Mod(_, _, _)(expr.pos))
        case syntax.Sub(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(IntST), IntST, expr.pos, Sub(_, _, _)(expr.pos))

        // Comparators take either int or char
        case syntax.Gt(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, IsReadAndComparable, BoolST, expr.pos, Gt(_, _, _)(expr.pos))
        case syntax.Geq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, IsReadAndComparable, BoolST, expr.pos, Geq(_, _, _)(expr.pos))
        case syntax.Lt(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, IsReadAndComparable, BoolST, expr.pos, Lt(_, _, _)(expr.pos))
        case syntax.Leq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, IsReadAndComparable, BoolST, expr.pos, Leq(_, _, _)(expr.pos))
        case syntax.And(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, expr.pos, And(_, _, _)(expr.pos))
        case syntax.Or(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Is(BoolST), BoolST, expr.pos, Or(_, _, _)(expr.pos))

        // These take in any types
        case syntax.Eq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Unconstrained, BoolST, expr.pos, Eq(_, _, _)(expr.pos))
        case syntax.Neq(arg1, arg2) =>
            checkBinOp(arg1, arg2, c, Unconstrained, BoolST, expr.pos, Neq(_, _, _)(expr.pos))
    }

    def checkBinOp(
        x: syntax.Expr,
        y: syntax.Expr,
        c: Constraint,
        argC: Constraint,
        resultT: SemType,
        exprPos: (Int, Int),
        build: (Expr, Expr, SemType) => Expr
    )(using ctx: TypeCheckerCtx[?]): (Option[SemType], Expr) = {
        val (xT, xC) = checkExpr(x, argC)
        val (yT, yC) = checkExpr(y, xT.fold(argC)(Is(_)))

        (xT.getOrElse(?), yT.getOrElse(?)) match {
            case (Is(t1: KnownType), Is(t2: KnownType)) if t1 != t2 =>
                ctx.error(
                  SemanticError(
                    (exprPos),
                    Some(ErrorRaw(s"argument of type ${t2}")),
                    Set(
                      ErrorRaw(s"type ${t1}")
                    ),
                    Set(s"operand type mismatch")
                  )
                )
            case _ =>
        }

        val ty = resultT.satisfies(c, exprPos) // temporal pos

        (ty, build(xC, yC, ty.getOrElse(?)))
    }

    def checkUnOp(
        x: syntax.Expr,
        c: Constraint,
        argCst: Constraint,
        resultT: SemType,
        build: (Expr, SemType) => Expr
    )(using ctx: TypeCheckerCtx[?]): (Option[SemType], Expr) = {
        val (argT, xC) = checkExpr(x, argCst)
        val ty = resultT.satisfies(c, x.pos)
        (ty, build(xC, ty.getOrElse(?)))
    }

    def mostSpecific(t1: Option[SemType], t2: Option[SemType]): SemType = (t1, t2) match {
        case (Some(?), Some(t)) => t
        case (Some(t), Some(?)) => t
        case (None, t)          => t.getOrElse(?)
        case _                  => ?
    }

    extension (semType: SemType)
        def conforms(c: Constraint, pos: (Int, Int))(using
            ctx: TypeCheckerCtx[?]
        ): Option[SemType] =
            (semType, c) match
                case (ArrayST(CharST), Is(StringST)) => Some(StringST)
                case (semType, c)                    => semType.satisfies(c, pos)

        def satisfies(c: Constraint, pos: (Int, Int))(using
            ctx: TypeCheckerCtx[?]
        ): Option[SemType] =
            (semType, c) match {
                case (?, Is(refT))   => Some(refT) // refT includes ? type.
                case (?, _)          => Some(?)
                case (inputT, Is(?)) => Some(inputT)
                case (ArrayST(elemT1), Is(ArrayST(elemT2))) =>
                    Some(ArrayST(elemT1.satisfies(Is(elemT2), pos).getOrElse(?)))
                case (PairST(fst1, snd1), Is(PairST(fst2, snd2))) =>
                    Some(
                      PairST(
                        fst1.satisfies(Is(fst2), pos).getOrElse(?),
                        snd1.satisfies(Is(snd2), pos).getOrElse(?)
                      )
                    )
                case (knownT: KnownType, Is(refT)) =>
                    if knownT == refT then Some(knownT)
                    else
                        ctx.error(
                          SemanticError(
                            pos,
                            Some(ErrorRaw(s"$knownT")),
                            Set(
                              ErrorRaw(s"$refT")
                            ),
                            Set(s"expected $refT, got $knownT")
                          )
                        )
                case (knownT @ (IntST | CharST), IsReadAndComparable)   => Some(knownT)
                case (knownT @ (PairST(_, _) | ArrayST(_)), IsFreeable) => Some(knownT)
                case (knownT, IsReadAndComparable) =>
                    ctx.error(
                      SemanticError(
                        pos,
                        Some(ErrorRaw(s"$knownT")),
                        Set(),
                        Set(s"$knownT is not a readable Type")
                      )
                    )
                case (knownT, IsFreeable) =>
                    ctx.error(
                      SemanticError(
                        pos,
                        Some(ErrorRaw(s"$knownT")),
                        Set(),
                        Set(s"$knownT is not a freeable Type")
                      )
                    )
            }

}

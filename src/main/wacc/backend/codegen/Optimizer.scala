package wacc.backend.codegen

import scala.collection.{mutable}
import scala.util.Try

import wacc.frontend.semantics.Program
import wacc.frontend.semantics.Stmt
import wacc.frontend.semantics.Id
import wacc.frontend.semantics.Expr
import wacc.frontend.semantics.IntL
import wacc.frontend.semantics.BoolL
import wacc.frontend.semantics.CharL
import wacc.frontend.semantics.RValue
import wacc.frontend.semantics.Skip
import wacc.frontend.semantics.VarDeclaration
import wacc.frontend.semantics.Assign
import wacc.frontend.semantics.Read
import wacc.frontend.semantics.Free
import wacc.frontend.semantics.Return
import wacc.frontend.semantics.Exit
import wacc.frontend.semantics.Print
import wacc.frontend.semantics.If
import wacc.frontend.semantics.While
import wacc.frontend.semantics.Block
import wacc.frontend.semantics.Stmts
import wacc.frontend.semantics.FunCall
import wacc.frontend.semantics.FstPairElem
import wacc.frontend.semantics.SndPairElem
import wacc.frontend.semantics.ArrayL
import wacc.frontend.semantics.ArraySL
import wacc.frontend.semantics.PairL
import wacc.frontend.semantics.LValue
import wacc.frontend.semantics.ArrayElem
import wacc.frontend.semantics.PairElem
import wacc.frontend.semantics.BinOpApp
import wacc.frontend.semantics.UnOpApp
import wacc.frontend.semantics.Not
import wacc.frontend.semantics.Neg
import wacc.frontend.semantics.Len
import wacc.frontend.semantics.Chr
import wacc.frontend.semantics.Ord
import wacc.frontend.semantics.Mul
import wacc.frontend.semantics.Div
import wacc.frontend.semantics.Mod
import wacc.frontend.semantics.Add
import wacc.frontend.semantics.Sub
import wacc.frontend.semantics.Gt
import wacc.frontend.semantics.Geq
import wacc.frontend.semantics.Lt
import wacc.frontend.semantics.Leq
import wacc.frontend.semantics.Eq
import wacc.frontend.semantics.Neq
import wacc.frontend.semantics.And
import wacc.frontend.semantics.Or
import wacc.frontend.semantics.ExternalFun
import wacc.frontend.semantics.Fun

object Optimizer {
    private type ConstantMap = mutable.Map[Id, Constants]
    private type Constants = IntL | BoolL | CharL

    def propagateConstants(ast: Program): Program = {
        implicit val constantMap: ConstantMap = mutable.Map()

        val Program(fs, main) = ast
        Program(
          fs.map {
              case f: ExternalFun => f.copy(body = stmtsPropagateConstants(f.body))(f.pos)
              case f: Fun         => f.copy(body = stmtsPropagateConstants(f.body))(f.pos)
          },
          stmtsPropagateConstants(main)
        )(ast.pos)
    }

    private def stmtsPropagateConstants(stmts: Stmts)(implicit constantMap: ConstantMap): Stmts =
        stmts.map(stmtPropagateConstants)

    private def stmtPropagateConstants(stmt: Stmt)(implicit constantMap: ConstantMap): Stmt =
        stmt match {
            case _: Skip => stmt
            case VarDeclaration(semType, id, rvalue) => {
                val newRvalue = evalRvalue(rvalue)
                if (newRvalue.isInstanceOf[Constants]) {
                    constantMap(id) = newRvalue.asInstanceOf[Constants]
                }
                VarDeclaration(semType, id, newRvalue)(stmt.pos)
            }
            case Assign(lvalue, rvalue) => {
                val newRvalue = evalRvalue(rvalue)
                if (lvalue.isInstanceOf[Id]) {
                    if (newRvalue.isInstanceOf[Constants]) {
                        constantMap(lvalue.asInstanceOf[Id]) = newRvalue.asInstanceOf[Constants]
                    } else {
                        constantMap.remove(lvalue.asInstanceOf[Id])
                    }
                }
                Assign(lvalue, newRvalue)(stmt.pos)
            }
            case Read(lvalue) =>
                lvalue match {
                    case id: Id => {
                        constantMap.remove(id)
                        stmt
                    }
                    case _ => stmt
                }
            case Free(expr)      => Free(evalExpr(expr))(stmt.pos)
            case Return(expr)    => Return(evalExpr(expr))(stmt.pos)
            case Exit(expr)      => Exit(evalExpr(expr))(stmt.pos)
            case Print(ln, expr) => Print(ln, evalExpr(expr))(stmt.pos)
            case If(cond, thenB, elseB) => {
                val newExpr = evalExpr(cond)
                newExpr match {
                    case BoolL(v) =>
                        if (v) {
                            If(newExpr, stmtsPropagateConstants(thenB), elseB)(stmt.pos)
                        } else {
                            If(newExpr, thenB, stmtsPropagateConstants(elseB))(stmt.pos)
                        }
                    case _ => {
                        stmtsRemoveConstants(thenB)
                        stmtsRemoveConstants(elseB)
                        stmt
                    }
                }
            }
            case While(_, body) => {
                stmtsRemoveConstants(body)
                stmt
            }
            case Block(statements) => Block(stmtsPropagateConstants(statements))(stmt.pos)
        }

    private def stmtsRemoveConstants(stmts: Stmts)(implicit constantMap: ConstantMap): Unit =
        stmts.toList.foreach(stmtRemoveConstants)

    private def stmtRemoveConstants(stmt: Stmt)(implicit constantMap: ConstantMap): Unit =
        stmt match {
            case VarDeclaration(_, id, _) => constantMap.remove(id)
            case Assign(id: Id, _)        => constantMap.remove(id)
            case Read(id: Id)             => constantMap.remove(id)
            case If(_, thenB, elseB) => {
                stmtsRemoveConstants(thenB)
                stmtsRemoveConstants(elseB)
            }
            case While(cond, body) => stmtsRemoveConstants(body)
            case Block(statements) => stmtsRemoveConstants(statements)
            case _                 => ()
        }

    private def evalArrayElem(
        arrayElem: ArrayElem
    )(implicit constantMap: ConstantMap): ArrayElem = {
        val ArrayElem(id, indexies, semType) = arrayElem
        ArrayElem(id, indexies.map(evalExpr), semType)(arrayElem.pos)
    }

    private def evalPairElem(pairElem: PairElem)(implicit constantMap: ConstantMap): PairElem =
        pairElem match {
            case FstPairElem(arg, semType) => FstPairElem(evalLvalue(arg), semType)(pairElem.pos)
            case SndPairElem(arg, semType) => SndPairElem(evalLvalue(arg), semType)(pairElem.pos)
        }

    private def evalLvalue(lvalue: LValue)(implicit constantMap: ConstantMap): LValue =
        lvalue match {
            case id: Id               => id
            case arrayElem: ArrayElem => evalArrayElem(arrayElem)
            case pairElem: PairElem   => evalPairElem(pairElem)
        }

    private def evalRvalue(rvalue: RValue)(implicit constantMap: ConstantMap): RValue =
        rvalue match {
            case expr: Expr => evalExpr(expr)
            case FunCall(fName, args, semType) =>
                FunCall(fName, args.map(evalExpr), semType)(rvalue.pos)
            case pairElem: PairElem     => evalPairElem(pairElem)
            case ArrayL(vs, semType)    => ArrayL(vs.map(evalExpr), semType)(rvalue.pos)
            case ArraySL(size, semType) => ArraySL(evalExpr(size), semType)(rvalue.pos)
            case PairL(firstV, secondV, semType) =>
                PairL(evalExpr(firstV), evalExpr(secondV), semType)(rvalue.pos)
        }

    private def evalExpr(expr: Expr)(implicit constantMap: ConstantMap): Expr = expr match {
        case id: Id               => constantMap.getOrElse(id, id)
        case unOp: UnOpApp        => evalUnOpApp(unOp)
        case binOp: BinOpApp      => evalBinOpApp(binOp)
        case arrayElem: ArrayElem => evalArrayElem(arrayElem)
        case _                    => expr
    }

    private def evalUnOpApp(unOp: UnOpApp)(implicit constantMap: ConstantMap): Expr = {
        def eval(builder: (Expr) => UnOpApp)(evaluater: (Expr) => Option[Constants]): Expr =
            val newExpr = evalExpr(unOp.arg)
            evaluater(newExpr).getOrElse(builder(newExpr))

        unOp match {
            case Not(arg, semType) =>
                eval(Not(_, semType)(unOp.pos)) {
                    case BoolL(v) => Some(BoolL(!v)(unOp.pos))
                    case _        => None
                }
            case Neg(arg, semType) =>
                eval(Neg(_, semType)(unOp.pos)) {
                    case IntL(v) => Try(Math.negateExact(v)).toOption.map(IntL(_)(unOp.pos))
                    case _       => None
                }
            case Len(arg, semType) => Len(evalExpr(arg), semType)(unOp.pos)
            case Chr(arg, semType) =>
                eval(Chr(_, semType)(unOp.pos)) {
                    case IntL(v) =>
                        if ((v & 0xffffff80) == 0) Some(CharL(v.toChar)(unOp.pos)) else None
                    case _ => None
                }
            case Ord(arg, semType) =>
                eval(Ord(_, semType)(unOp.pos)) {
                    case CharL(v) => Some(IntL(v.toInt)(unOp.pos))
                    case _        => None
                }
        }
    }

    private def evalBinOpApp(binOp: BinOpApp)(implicit constantMap: ConstantMap): Expr = {
        def eval(builder: (Expr, Expr) => BinOpApp)(
            evaluater: (Expr, Expr) => Option[Constants]
        ): Expr =
            val newArg1 = evalExpr(binOp.arg1)
            val newArg2 = evalExpr(binOp.arg2)
            evaluater(newArg1, newArg2).getOrElse(builder(newArg1, newArg2))

        def intEvaluator(op: (Int, Int) => Int): (Expr, Expr) => Option[Constants] = (arg1, arg2) =>
            (arg1, arg2) match {
                case (IntL(v1), IntL(v2)) => Try(op(v1, v2)).toOption.map(IntL(_)(binOp.pos))
                case _                    => None
            }

        def boolEvaluator(op: (Boolean, Boolean) => Boolean): (Expr, Expr) => Option[Constants] =
            (arg1, arg2) =>
                (arg1, arg2) match {
                    case (BoolL(v1), BoolL(v2)) => Some(BoolL(op(v1, v2))(binOp.pos))
                    case _                      => None
                }

        def genericBoolEvaluator(
            opInt: (Int, Int) => Boolean,
            opChar: (Char, Char) => Boolean,
            opBool: (Boolean, Boolean) => Boolean
        ): (Expr, Expr) => Option[Constants] =
            (arg1, arg2) =>
                (arg1, arg2) match {
                    case (IntL(v1), IntL(v2))   => Some(BoolL(opInt(v1, v2))(binOp.pos))
                    case (CharL(v1), CharL(v2)) => Some(BoolL(opChar(v1, v2))(binOp.pos))
                    case (BoolL(v1), BoolL(v2)) => Some(BoolL(opBool(v1, v2))(binOp.pos))
                    case _                      => None
                }

        binOp match {
            case Mul(_, _, semType) =>
                eval(Mul(_, _, semType)(binOp.pos))(intEvaluator(Math.multiplyExact(_, _)))
            case Div(_, _, semType) => eval(Div(_, _, semType)(binOp.pos))(intEvaluator(_ / _))
            case Mod(_, _, semType) => eval(Mod(_, _, semType)(binOp.pos))(intEvaluator(_ % _))
            case Add(_, _, semType) =>
                eval(Add(_, _, semType)(binOp.pos))(intEvaluator(Math.addExact(_, _)))
            case Sub(_, _, semType) =>
                eval(Sub(_, _, semType)(binOp.pos))(intEvaluator(Math.subtractExact(_, _)))
            case Gt(_, _, semType) =>
                eval(Gt(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ > _, _ > _, _ > _))
            case Geq(_, _, semType) =>
                eval(Geq(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ >= _, _ >= _, _ >= _))
            case Lt(_, _, semType) =>
                eval(Lt(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ < _, _ < _, _ < _))
            case Leq(_, _, semType) =>
                eval(Leq(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ <= _, _ <= _, _ <= _))
            case Eq(_, _, semType) =>
                eval(Eq(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ == _, _ == _, _ == _))
            case Neq(_, _, semType) =>
                eval(Neq(_, _, semType)(binOp.pos))(genericBoolEvaluator(_ != _, _ != _, _ != _))
            case And(_, _, semType) => eval(And(_, _, semType)(binOp.pos))(boolEvaluator(_ && _))
            case Or(_, _, semType)  => eval(Or(_, _, semType)(binOp.pos))(boolEvaluator(_ || _))
        }
    }
}

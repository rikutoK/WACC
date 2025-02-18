package wacc.backend.codegen

import scala.collection.{mutable}
import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}
import wacc.backend.codegen.Instruction

class RegisterCtx() {
    var callerSavedArgs = List[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    var callerSavedGeneral = List[Reg](X9, X10, X11, X12, X13, X14, X15)
    var calleeSaved = List[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)
}

object RegisterCtx {
    val allCallerSavedArgs = Set[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    val allCallerSavedGeneral = Set[Reg](X9, X10, X11, X12, X13, X14, X15)
    val allCalleeSaved = Set[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)
}

object CodeGenerator {
    type VarMemMap = mutable.Map[String, Option[Reg]]
    
    def generateAssembly(ast: Program): List[Instruction] = {
        implicit val varToMem: VarMemMap = mutable.Map()

        ast.fs.flatMap(generateFromFun(_, RegisterCtx())) ++ ast.main.toList.flatMap(generateFromStmt(_, RegisterCtx()))
    }

    private def generateFromFun(fun: Fun, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = {
        val Fun(_, name, params, body) = fun

        // First set up the regCtx
        regCtx.callerSavedArgs = RegisterCtx.allCallerSavedArgs.toList
        params.foreach { case Parameter(_, Id(id, _)) =>
            regCtx.callerSavedArgs match {
                case r :: rs =>
                    varToMem(id) = Some(r)
                    regCtx.callerSavedArgs = rs
                case Nil     => ???
            }
        }

        body.map(generateFromStmt(_, regCtx)).reduce(_ ++= _)
    }

    private def getNextReg(regCtx: RegisterCtx): Reg = {
        ???
    }

    private def generateFromStmt(stmt: semantics.Stmt, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = stmt match {
        case stmt: semantics.Skip   => ListBuffer()
        case semantics.VarDeclaration(_type, name, value) => ListBuffer()
        case semantics.Assign(target, value) => ListBuffer()
        case semantics.Read(target) => ListBuffer()
        case semantics.Free(expr) => ListBuffer()
        case semantics.Return(expr) => 
            val target = getNextReg(regCtx)
            generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Return)
        case semantics.Exit(expr)   =>
            val target = getNextReg(regCtx)
            generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Exit)
        case semantics.Print(ln, expr) => ListBuffer()
        case semantics.If(cond, thenB, elseB) => ListBuffer()
        case semantics.While(cond, body) => ListBuffer()
        case semantics.Block(statments) => ListBuffer()
    }

    private def generateFromExpr(expr: semantics.Expr, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = expr match {
        case semantics.IntL(v) => ListBuffer()
        case semantics.BoolL(v) => ListBuffer()
        case semantics.CharL(v) => ListBuffer()
        case semantics.StringL(v) => ListBuffer()
        case semantics.NullPair(t) => ListBuffer()
        case semantics.Id(v, _type) => ListBuffer()
        case semantics.ArrayElem(ref, indecies, _type) => ListBuffer()
    }

    private def generateFromLValue(lvalue: semantics.LValue, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = lvalue match {
        case semantics.ArrayElem(ref, indecies, _type) => ListBuffer()
        case semantics.FstPairElem(arg, _type) => ListBuffer()
        case semantics.Id(arg, _type) => ListBuffer()
        case semantics.SndPairElem(arg, _type) => ListBuffer()
    }

    private def generateFromRValue(rvalue: semantics.RValue, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = rvalue match {
        case x: Expr => generateFromExpr(x, retReg, regCtx)
        case semantics.FunCall(name, args, _) => ListBuffer()
        case semantics.FstPairElem(arg, _type) => ListBuffer()
        case semantics.SndPairElem(arg, _type) => ListBuffer()
        case semantics.ArrayL(v, _type) => ListBuffer()
        case semantics.PairL(firstV, secondV, _type) => ListBuffer()
    }

    private def generateFromBinOpApp(binOp: semantics.BinOpApp, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = binOp match {
        case semantics.Mul(arg1, arg2, _type) => ListBuffer()
        case semantics.Div(arg1, arg2, _type) => ListBuffer()
        case semantics.Mod(arg1, arg2, _type) => ListBuffer()
        case semantics.Add(arg1, arg2, _type) => ListBuffer()
        case semantics.Sub(arg1, arg2, _type) => ListBuffer()
        case semantics.Gt(arg1, arg2, _type) => ListBuffer()
        case semantics.Geq(arg1, arg2, _type) => ListBuffer()
        case semantics.Lt(arg1, arg2, _type) => ListBuffer()
        case semantics.Leq(arg1, arg2, _type) => ListBuffer()
        case semantics.Eq(arg1, arg2, _type) => ListBuffer()
        case semantics.Neq(arg1, arg2, _type) => ListBuffer()
        case semantics.And(arg1, arg2, _type) => ListBuffer()
        case semantics.Or(arg1, arg2, _type) => ListBuffer()
    }

    private def generateFromUnOpApp(unOp: semantics.UnOpApp, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = unOp match {
        case semantics.Not(arg, _type) => ListBuffer()
        case semantics.Neg(arg, _type) => ListBuffer()
        case semantics.Len(arg, _type) => ListBuffer()
        case semantics.Ord(arg, _type) => ListBuffer()
        case semantics.Chr(arg, _type) => ListBuffer()
    }
}

extension (asms: List[Instruction])
    def format(): String = {
        // TODO: Sort the indentation
        AsmBase.header ++ AsmBase.mainPush ++ asms
            .map(_.format())
            .mkString("\n") ++ "\n" ++ AsmBase.mainPop
    }

object AsmBase {
    val header: String = """.data
.align 4
.text
.global main
"""
    val mainPush: String = """main:
    stp fp, lr, [sp, #-16]!
    mov fp, sp
"""
    val mainPop: String = """    mov x0, #0
    ldp fp, lr, [sp], #16
    ret
"""
}

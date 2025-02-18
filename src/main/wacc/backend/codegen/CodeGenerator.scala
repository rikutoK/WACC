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
    
    def generateAssembly(ast: Program, symbolTable: SymbolTable): List[Instruction] = {
        implicit val varToMem: VarMemMap = mutable.Map()
        symbolTable.keys.foreach { key => varToMem(key) = None }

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
        case semantics.Return(expr) => 
            val target = getNextReg(regCtx)
            generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Return)
        case semantics.Exit(expr)   =>
            val target = getNextReg(regCtx)
            generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Exit)
        case FunCall(id, exprs, t)  => ???
        case _                      => ???
    }

    private def generateFromExpr(expr: semantics.Expr, retReg: Reg, regCtx: RegisterCtx)(implicit varToMem: VarMemMap): ListBuffer[Instruction] = expr match {
        case IntL(v) => ListBuffer()
        case FunCall(name, args, _) => ListBuffer()
        case _       => ListBuffer()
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

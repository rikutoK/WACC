package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}

class RegisterCtx {
    var callerSavedArgs = List[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    var callerSavedGeneral = List[Reg](X9, X10, X11, X12, X13, X14, X15)
    var calleeSaved = List[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)
}

object CodeGenerator {
    private val allCallerSavedArgs = Set[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    private val allCallerSavedGeneral = Set[Reg](X9, X10, X11, X12, X13, X14, X15)
    private val allCalleeSaved = Set[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)

    def generateAssembly(ast: Program): List[Instruction] = {
        given RegisterCtx()
        ast.fs.flatMap(generateFromFun) ++ ast.main.toList.flatMap(generateFromStmt)
    }

    private def generateFromFun(fun: Fun)(implicit regCtx: RegisterCtx): List[Instruction] =
        fun match {
            // placeholder
            case _ => Nil
        }

    private def generateFromStmt(
        stmt: semantics.Stmt
    )(implicit regCtx: RegisterCtx): List[Instruction] = stmt match {
        case stmt: semantics.Skip   => List(codegen.Skip)
        case stmt: semantics.Return => List(codegen.Return)
        case semantics.Exit(expr)   => List(codegen.Exit(generateFromExpr(expr, X8)))
        case FunCall(id, exprs, t)  =>
        case _                      => Nil
    }

    private def generateFromExpr(expr: semantics.Expr, retReg: Reg)(implicit
        regCtx: RegisterCtx
    ): List[Instruction] = expr match {
        case IntL(v)    => Immediate(v)
        case FunCall(l) =>
        case _          => Immediate(0)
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

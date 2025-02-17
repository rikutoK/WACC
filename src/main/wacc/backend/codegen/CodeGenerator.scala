package wacc.backend.codegen

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}

object CodeGenerator {
    def generateAssembly(ast: Program): List[Instruction] = {
        ast.fs.flatMap(generateFromFun) ++ ast.main.toList.flatMap(generateFromStmt)
    }

    private def generateFromFun(fun: Fun): List[Instruction] = fun match {
        // placeholder
        case _ => Nil
    }

    private def generateFromStmt(stmt: semantics.Stmt): List[Instruction] = stmt match {
        case stmt: semantics.Skip   => List(codegen.Skip)
        case stmt: semantics.Return => List(codegen.Return)
        case semantics.Exit(expr)   => List(codegen.Exit(generateFromExpr(expr)))
        case _                      => Nil
    }

    private def generateFromExpr(expr: semantics.Expr): Argument = expr match {
        case IntL(v) => Immediate(v)
        case _       => Immediate(0)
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

package wacc

import org.scalatest.funspec.AnyFunSpec

import wacc.syntax.*
import wacc.syntax.{Program, Id, VarDeclaration, Assign, IntL, IntT, QualifiedName}
import wacc.semantics.{SemType, IntST, SemanticError, SemanticsAnalyzer}
import cats.data.NonEmptyList
import wacc.semantics.MutableSymbolTable
import wacc.semantics.MutableFunctionTable
import scala.collection.mutable.ListBuffer
import scala.collection.mutable
import scala.language.implicitConversions

class Rename extends AnyFunSpec {

    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    implicit def toStmts[T](list: NonEmptyList[((Int, Int)) => T]): NonEmptyList[T] =
        list.map(insertPos)
    implicit def toStmts[T](list: List[((Int, Int)) => T]): List[T] = list.map(insertPos)

    ignore("Basic Rename") {
        val ast: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Assign(Id("x"): Id, IntL(1): IntL)
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val renamedAST: Program = SemanticsAnalyzer.rename(ast)

        val expectedAST = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assert(renamedAST == expectedAST, "Renamed AST does not match")
        assert(symbolTable == expectedSymbolTable, "Symbol table does not match")
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    // it("Function Collision") {
    //     val ast = Program(
    //       List(
    //         Fun(IntT(), Id("f"), List(), NonEmptyList.of(Return(IntL(0)))),
    //         Fun(BoolT(), Id("f"), List(), NonEmptyList.of(Return(BoolL(true))))
    //       ),
    //       NonEmptyList.of(
    //         VarDeclaration(IntT(), Id("x"), IntL(0))
    //       )
    //     )

    //     implicit val symbolTable: MutableSymbolTable = mutable.Map()
    //     implicit val functionTable: MutableFunctionTable = mutable.Map()
    //     implicit val errors: ListBuffer[SemanticError] = ListBuffer()

    //     val renamedAST: Program = SemanticsAnalyzer.rename(ast)
    // }
}

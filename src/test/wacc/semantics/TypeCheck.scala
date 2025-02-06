package wacc

import org.scalatest.funspec.AnyFunSpec

import wacc.syntax.{Program, Id, VarDeclaration, Assign, IntL, CharL, IntT, QualifiedName}
import wacc.semantics.{SemType, IntST, SemanticError, TypeChecker}
import cats.data.NonEmptyList

class TypeCheckTest extends AnyFunSpec {

    it("Basic Type Assignment") {
        val renamedAST = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT()((0, 0)), Id(QualifiedName("x-0"))((0, 1)), IntL(0)((0, 3)))(
              (0, 0)
            ),
            Assign(Id(QualifiedName("x-0"))((1, 0)), IntL(1)((1, 1)))((1, 0))
          )
        )((0, 0))

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                fail("Expected no Errors.")
            case Right(program) =>
                println(program)
                assert(true)
        }
    }

    it("Invalid Type Assignment") {
        val renamedAST = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT()((0, 0)), Id(QualifiedName("x-0"))((0, 1)), IntL(0)((0, 3)))(
              (0, 0)
            ),
            Assign(Id(QualifiedName("x-0"))((1, 0)), CharL('0')((1, 1)))((1, 0))
          )
        )((0, 0))

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                assert(errors.length == 1)
            case Right(program) =>
                println(program)
                fail("Expected failure.")
        }
    }
}

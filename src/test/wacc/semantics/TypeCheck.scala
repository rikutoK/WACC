package wacc

import org.scalatest.funspec.AnyFunSpec

import wacc.syntax.{
    Program,
    Id,
    VarDeclaration,
    Assign,
    IntL,
    CharL,
    IntT,
    QualifiedName,
    Add,
    And,
    BoolL,
    BoolT,
    CharT,
    StringL,
    Ord
}
import wacc.semantics.{SemType, IntST, SemanticError, TypeChecker, BoolST, CharST}
import cats.data.NonEmptyList
import scala.language.implicitConversions

class TypeCheckTest extends AnyFunSpec {

    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    implicit def toStmts[T](list: NonEmptyList[((Int, Int)) => T]): NonEmptyList[T] =
        list.map(insertPos)
    implicit def toStmts[T](list: List[((Int, Int)) => T]): List[T] = list.map(insertPos)

    it("Basic Type Assignment") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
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
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Assign(Id(QualifiedName("x-0")), CharL('0'))
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                assert(errors.length == 1)
            case Right(program) =>
                println(program)
                fail("Expected failure.")
        }
    }

    it("Basic Binary Operations") {
        val renamedAST = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              IntT(),
              Id(QualifiedName("x-0")),
              Add(IntL(1), IntL(2))
            ),
            VarDeclaration(
              BoolT(),
              Id(QualifiedName("x-1")),
              And(BoolL(true), BoolL(false))
            ),
            VarDeclaration(
              CharT(),
              Id(QualifiedName("x-2")),
              CharL('a')
            ),
            VarDeclaration(
              IntT(),
              Id(QualifiedName("x-3")),
              Ord(Id(QualifiedName("x-2")))
            )
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x"),
          "x-1" -> (BoolST, "x"),
          "x-2" -> (CharST, "x"),
          "x-3" -> (IntST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                fail("Expected no Errors.")
            case Right(program) =>
                println(program)
                assert(true)
        }
    }

    it("Invalid Binary Operations") {
        val renamedAST = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              CharT(),
              Id(QualifiedName("x-0")),
              Add(IntL(1), IntL(2))
            ),
            VarDeclaration(
              BoolT(),
              Id(QualifiedName("x-1")),
              And(BoolL(true), StringL("false"))
            ),
            VarDeclaration(
              BoolT(),
              Id(QualifiedName("x-2")),
              And(Id(QualifiedName("x-0")), Id(QualifiedName("x-1")))
            )
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (CharST, "x"),
          "x-1" -> (BoolST, "x"),
          "x-2" -> (BoolST, "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                assert(errors.length == 3)
            case Right(program) =>
                println(program)
                fail("Expected failure.")
        }
    }
}

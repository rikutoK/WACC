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
    PairT,
    PairL,
    StringL,
    Print,
    ArrayElem,
    Ord
}
import wacc.semantics.{SemType, IntST, SemanticError, TypeChecker, BoolST, CharST, ?}
import cats.data.NonEmptyList
import scala.language.implicitConversions
import wacc.syntax.PairT
import wacc.syntax.FstPairElem
import wacc.semantics.PairST
import wacc.syntax.ArrayT
import wacc.syntax.ArrayL
import wacc.syntax.ArrayElem
import wacc.semantics.ArrayST
import wacc.syntax.Fun
import wacc.syntax.Return
import wacc.syntax.FunCall
import wacc.syntax.SndPairElem
import wacc.syntax.Read
import wacc.syntax.StringT
import wacc.semantics.StringST
import wacc.syntax.ErasedPairT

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

    it("Pair Type Assginemnt") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairT(IntT(), BoolT()),
              Id(QualifiedName("x-0")),
              PairL(IntL(0), BoolL(true))
            ),
            Assign(FstPairElem(Id(QualifiedName("x-0"))), IntL(2)), // Correct access
            Assign(FstPairElem(SndPairElem(Id(QualifiedName("x-0")))), IntL(2)) // Invalid access
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (PairST(IntST, BoolST), "x")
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

    it("Read to pair int") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairT(IntT(), IntT()),
              Id(QualifiedName("x-0")),
              PairL(IntL(0), IntL(0))
            ),
            Read(FstPairElem(Id(QualifiedName("x-0"))))
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (PairST(IntST, IntST), "x")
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

    it("Array Type Assginemnt") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              ArrayT(IntT()),
              Id(QualifiedName("x-0")),
              ArrayL(List(IntL(3), BoolL(false))) // Array literal containing wrong type
            ),
            Assign(ArrayElem(Id(QualifiedName("x-0")), List(IntL(0))), IntL(0))
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (ArrayST(IntST), "x")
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

    it("Multi-dimensional array type") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              ArrayT(IntT()),
              Id(QualifiedName("x-0")),
              ArrayL(List(IntL(3)))
            ),
            VarDeclaration(
              ArrayT(ArrayT(IntT())),
              Id(QualifiedName("x-1")),
              ArrayL(List(Id(QualifiedName("x-0"))))
            ),
            Assign(
              ArrayElem(Id(QualifiedName("x-1")), List(IntL(0), IntL(0))),
              IntL(0)
            ), // Valid access to 2D array
            Assign(
              ArrayElem(Id(QualifiedName("x-1")), List(IntL(0), IntL(0), IntL(0))),
              IntL(0)
            ), // Invalid access
            Assign(
              ArrayElem(Id(QualifiedName("x-1")), List(IntL(0))),
              ArrayL(List(BoolL(true)))
            ) // Invalid assignment
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (ArrayST(IntST), "x"),
          "x-1" -> (ArrayST(ArrayST(IntST)), "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                assert(errors.length == 2)
            case Right(program) =>
                println(program)
                fail("Expected failure.")
        }
    }

    it("Function declaration") {
        val renamedAST: Program = Program(
          List(
            Fun(
              IntT(),
              Id(QualifiedName("f")),
              List(),
              NonEmptyList.of(Return(IntL(0)))
            ), // Correct declaration
            Fun(
              IntT(),
              Id(QualifiedName("g")),
              List(),
              NonEmptyList.of(Return(BoolL(true)))
            ) // Incorrect declaration
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntT(),
              Id(QualifiedName("x-0")),
              FunCall(Id(QualifiedName("f")), List()) // Valid function call
            ),
            Assign(
              Id(QualifiedName("x-0")),
              FunCall(Id(QualifiedName("f")), List(IntL(0)))
            ) // Invalid number of arguments
          )
        )

        val functionTable = Map[String, (SemType, List[SemType])](
          "f" -> (IntST, List()),
          "g" -> (BoolST, List())
        )

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (ArrayST(IntST), "x"),
          "x-1" -> (ArrayST(ArrayST(IntST)), "x")
        )

        val result = TypeChecker.typeCheck(renamedAST, functionTable, symbolTable)
        result match {
            case Left(errors) =>
                println(errors.toString())
                assert(errors.length == 2)
            case Right(program) =>
                println(program)
                fail("Expected failure.")
        }
    }

    it("Char array to string assignment") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(ArrayT(CharT()), Id(QualifiedName("x-0")), ArrayL(List(CharL('a')))),
            VarDeclaration(StringT(), Id(QualifiedName("x-1")), Id(QualifiedName("x-0")))
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (ArrayST(CharST), "x"),
          "x-1" -> (StringST, "x")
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

    it("Pair Exchange") {
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairT(IntT(), IntT()),
              Id(QualifiedName("x-0")),
              PairL(IntL(0), IntL(0))
            ),
            VarDeclaration(
              PairT(ErasedPairT(), IntT()),
              Id(QualifiedName("y-0")),
              PairL(Id(QualifiedName("y-0")), IntL(0))
            ),
            Assign(
              FstPairElem(FstPairElem(Id(QualifiedName("y-0")))),
              SndPairElem(FstPairElem(Id(QualifiedName("y-0"))))
            )
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (PairST(IntST, IntST), "x"),
          "y-0" -> (PairST(?, IntST), "y")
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
    it("Char Array in String Array") {
        // begin
        //     char[] testArr = ['a', 'b', 'c'];
        //     string[] arr = ["testArr", "box", "foo", "bar"]
        // end
        val renamedAST: Program = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              ArrayT(CharT()),
              Id("testArr"),
              ArrayL(List(CharL('a'), CharL('b'), CharL('c')))
            ),
            VarDeclaration(
              ArrayT(StringT()),
              Id("arr"),
              ArrayL(List(Id("testArr"), StringL("box"), StringL("foo"), StringL("bar")))
            )
          )
        )

        val functionTable: Map[String, (SemType, List[SemType])] = Map()

        val symbolTable = Map[String, (SemType, String)](
          "x-0" -> (PairST(IntST, IntST), "x"),
          "y-0" -> (PairST(?, IntST), "y")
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
}

// # a char[] can fit into a string[]
// # Thanks to Iurii Zamiatin for finding this

// # Output:

// # Program:

// begin
//     char[] testArr = ['a', 'b', 'c'];
//     string[] arr = [testArr, "box", "foo", "bar"]
// end

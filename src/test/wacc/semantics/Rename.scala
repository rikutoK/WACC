package wacc.frontend.semantics

import org.scalatest.funspec.AnyFunSpec
import scala.language.implicitConversions
import scala.collection.mutable.ListBuffer
import scala.collection.mutable
import cats.data.NonEmptyList

import wacc.frontend.syntax.*
import wacc.frontend._import.Importer
import wacc.frontend.{_import}

class Rename extends AnyFunSpec {
    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    implicit def toStmts[T](list: NonEmptyList[((Int, Int)) => T]): NonEmptyList[T] =
        list.map(insertPos)
    implicit def toStmts[T](list: List[((Int, Int)) => T]): List[T] = list.map(insertPos)

    it("Basic Rename") {
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Assign(Id("x"), IntL(1))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assert(errors.isEmpty, "Unexpected error")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Rename just testing") {
        // The program is not semantically valid but purely to test the renamer
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Free(Id("x")),
            Read(Id("x"))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Free(Id(QualifiedName("x-0"))),
            Read(Id(QualifiedName("x-0")))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assert(errors.isEmpty, "Unexpected error")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Rename id inside statements") {
        // The program is not semantically valid but purely to test the renamer
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Read(Id("x")),
            Free(Id("x")),
            Return(Id("x")),
            Exit(Id("x")),
            Print(true, Id("x")),
            If(
              Id("x"),
              NonEmptyList.of(Assign(Id("x"), IntL(1))),
              NonEmptyList.of(Assign(Id("x"), IntL(2)))
            ),
            While(Id("x"), NonEmptyList.of(Assign(Id("x"), IntL(1))))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Read(Id(QualifiedName("x-0"))),
            Free(Id(QualifiedName("x-0"))),
            Return(Id(QualifiedName("x-0"))),
            Exit(Id(QualifiedName("x-0"))),
            Print(true, Id(QualifiedName("x-0"))),
            If(
              Id(QualifiedName("x-0")),
              NonEmptyList.of(Assign(Id(QualifiedName("x-0")), IntL(1))),
              NonEmptyList.of(Assign(Id(QualifiedName("x-0")), IntL(2)))
            ),
            While(
              Id(QualifiedName("x-0")),
              NonEmptyList.of(Assign(Id(QualifiedName("x-0")), IntL(1)))
            )
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assert(errors.isEmpty, "Unexpected error")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Rename id inside expressions") {
        // The program is not semantically valid but purely to test the renamer
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Assign(Id("x"), Mul(Id("x"), Add(Id("x"), Not(Id("x"))))),
            Assign(Id("x"), Lt(Id("x"), Len(Id("x")))),
            Assign(Id("x"), And(Id("x"), Or(Id("x"), Id("x"))))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Assign(
              Id(QualifiedName("x-0")),
              Mul(
                Id(QualifiedName("x-0")),
                Add(Id(QualifiedName("x-0")), Not(Id(QualifiedName("x-0"))))
              )
            ),
            Assign(
              Id(QualifiedName("x-0")),
              Lt(Id(QualifiedName("x-0")), Len(Id(QualifiedName("x-0"))))
            ),
            Assign(
              Id(QualifiedName("x-0")),
              And(Id(QualifiedName("x-0")), Or(Id(QualifiedName("x-0")), Id(QualifiedName("x-0"))))
            )
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assert(errors.isEmpty, "Unexpected error")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Redeclaration in the same scope") {
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            VarDeclaration(BoolT(), Id("x"), BoolL(true)),
            Assign(Id("x"), IntL(1))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            VarDeclaration(BoolT(), Id(QualifiedName("x-1")), BoolL(true)),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x"),
          "x-1" -> (BoolST, "x")
        )

        assert(errors.size > 0, "Vairable redecelartion error expected but not thrown")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Variable reference from parent scope") {
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Block(
              NonEmptyList.of(
                Assign(Id("x"), IntL(1))
              )
            ),
            Assign(Id("x"), IntL(1))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Block(
              NonEmptyList.of(
                Assign(Id(QualifiedName("x-0")), IntL(1))
              )
            ),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x")
        )

        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Redeclaration on a different scope") {
        val ast: Program = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0)),
            Block(
              NonEmptyList.of(
                VarDeclaration(BoolT(), Id("x"), BoolL(true)),
                Assign(Id("x"), BoolL(false))
              )
            ),
            Assign(Id("x"), IntL(1))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val renamedAST: _import.Program = Renamer.rename(rAst)

        val expectedAST: _import.Program = _import.Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id(QualifiedName("x-0")), IntL(0)),
            Block(
              NonEmptyList.of(
                VarDeclaration(BoolT(), Id(QualifiedName("x-1")), BoolL(true)),
                Assign(Id(QualifiedName("x-1")), BoolL(false))
              )
            ),
            Assign(Id(QualifiedName("x-0")), IntL(1))
          )
        )

        val expectedSymbolTable = Map[String, (SemType, String)](
          "x-0" -> (IntST, "x"),
          "x-1" -> (BoolST, "x")
        )

        assert(errors.isEmpty, "Unexpected error")
        assertResult(expectedAST, "Renamed AST does not match") { renamedAST }
        assertResult(expectedSymbolTable, "Symbol table does not match") { symbolTable }
        assert(functionTable.isEmpty, "Unexpected entry in function table")
    }

    it("Function Collision") {
        val ast: _import.Program = _import.Program(
          List(
            _import.Fun(false, IntT(), Id("f"), List(), NonEmptyList.of(Return(IntL(0)))),
            _import.Fun(false, BoolT(), Id("f"), List(), NonEmptyList.of(Return(BoolL(true))))
          ),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("x"), IntL(0))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        Renamer.rename(ast)

        assert(!errors.isEmpty, "Function redeclaration error expected but not thrown")
        assert(functionTable.size == 1, "Should only have 1 function entry in case of duplication")
    }

    it("Char Array in String Array") {
        val ast = Program(
          List(),
          List(),
          NonEmptyList.of(
            VarDeclaration(IntT(), Id("number"), IntL(42)),
            Print(true, Id("NUMBER"))
          )
        )

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val _ = Renamer.rename(rAst)

        assert(symbolTable.size == 2, "Should only have 1 function entry in case of duplication")
    }
    it("Identifier Case Sensitivity") {
        val ast = Program(
          List(),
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

        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val rAst: _import.Program = Importer.convertToImportAST(ast)
        val _ = Renamer.rename(rAst)

        assert(symbolTable.size == 2, "Should only have 1 function entry in case of duplication")
    }
}

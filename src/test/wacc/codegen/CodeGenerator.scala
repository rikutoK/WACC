package wacc.backend.codegen

import org.scalatest.funspec.AnyFunSpec
import cats.data.NonEmptyList
import scala.language.implicitConversions
import scala.collection.mutable.ListBuffer
import scala.collection.mutable

import wacc.backend.{codegen}
import wacc.frontend.semantics.*
import wacc.frontend.{semantics}

class CodeGenTest extends AnyFunSpec {

    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))

    val codeGenerator = CodeGenerator

    extension (semType: SemType) {
        private def size: Int = (semType: @unchecked) match {
            case BoolST | CharST                      => 1
            case IntST                                => 4
            case StringST | ArrayST(_) | PairST(_, _) => 8 // Pointer type
        }
    }

    it("should have main label") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            semantics.Skip()
          )
        )
        val result = codeGenerator.generateAssembly(waccCode)
        val expect = ListBuffer(Global(GlobalLabel.main))

        assert(result.nonEmpty, "Generated assembly should not be empty")
        assertResult(true)(result.containsSlice(expect))
    }

    it("should generate functions") {
        val fun = Fun(
          retT = IntST,
          name = Id("add", IntST),
          params = List(Parameter(IntST, Id("a", IntST)), Parameter(IntST, Id("b", IntST))),
          body = NonEmptyList.of(Return(semantics.Add(Id("a", IntST), Id("b", IntST), IntST)))
        )
        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            semantics.Skip()
          )
        )
        val result = codeGenerator.generateAssembly(waccCode)
        val expect = ListBuffer(DefLabel(LocalLabel("add")))

        assertResult(true)(result.containsSlice(expect))
    }

    it("should assign variables") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              IntL(5)
            )
          )
        )
        val result = codeGenerator.generateAssembly(waccCode)
        val expect = ListBuffer(Move(calcReg1, Imm(5)))

        assertResult(true)(result.containsSlice(expect))
    }

    it("should call the generated functions") {
        val fun = Fun(
          retT = IntST,
          name = Id("add", IntST),
          params = List(Parameter(IntST, Id("a", IntST)), Parameter(IntST, Id("b", IntST))),
          body = NonEmptyList.of(Return(semantics.Add(Id("a", IntST), Id("b", IntST), IntST)))
        )
        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              semantics.FunCall(Id("add", IntST), List(IntL(1), IntL(2)), IntST)
            )
          )
        )
        val result = codeGenerator.generateAssembly(waccCode)
        val expect = ListBuffer(codegen.Call(LocalLabel("add")))

        assertResult(true)(result.containsSlice(expect))
    }

    it("should allocate the variable in memory") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntST, Id("x", IntST), IntL(1)),
            VarDeclaration(CharST, Id("y", CharST), CharL('a')),
            VarDeclaration(BoolST, Id("z", BoolST), BoolL(false))
          )
        )
        implicit val varToMem: CodeGenerator.VarMemMap = mutable.Map()
        val offset = CodeGenerator.mapVarToMem(waccCode.main)

        assert(varToMem.contains("x"))
        assert(varToMem.contains("y"))
        assert(varToMem.contains("z"))
        assert(offset % 16 == 0, "should be 16-byte aligned.")
    }

    it("should be able to generate functions without parameters") {
        pending
    }

    it("should be able to generate functions with maximum parameters") {
        // some arguments should be pushed to the stack.
        pending
    }

    it("should not have variables that shadow a seperate scope") {
        pending
    }

    it("should handle the case for deeply nested conditionals and loops") {
        pending
    }

    it("should handle recursive functions") {
        // fibonacci or factorial
        pending
    }

    it("should be able to handle large numbers of local variables") {
        pending
    }

    it("should be able to create nested pairs") {
        pending
    }

    it("should have correct pairElem assignments") {
        // check if the values changein fst and snd
        pending
    }

    it("should have proper memory alignemnt in pairs") {
        pending
    }

    it("should be able to copy pairs") {
        pending
    }

    it("should be able to reuse the memory that was freed.") {
        pending
    }

    it("should be able to handle an array of pairs") {
        pending
    }

    it("should be able to handle 2D arrays") {
        pending
    }

    it("should be able to copy contents into another array") {
        pending
    }

    it("should have changes in both arrays when one is aliased to another") {
        pending
    }

    it("should print char[] with PrintString") {
        pending
    }

    it("should handle strings being stored in pairs") {
        pending
    }
}

package wacc.backend.codegen

import org.scalatest.funspec.AnyFunSpec
import cats.data.NonEmptyList
import scala.language.implicitConversions
import scala.collection.mutable.ListBuffer
import scala.collection.mutable
import java.nio.file.{Files, Path}

import wacc.backend.{codegen}
import wacc.{writeToFile, Qemu, CrossCompiler}
import wacc.frontend.semantics.*
import wacc.frontend.{semantics}

class CodeGenTest extends AnyFunSpec {

    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    given mainFileCtx: FileCtx = FileCtx("DummyCtx", 1)

    val codeGenerator = CodeGenerator

    def assertAssemblyCompiles(assembly: String): Unit = {
        val tempAsm: Path = Files.createTempFile("asm-", ".s")
        writeToFile(tempAsm.toString(), assembly)
        val tempExe: Path = Files.createTempFile("exe-", "")

        val compileExitCode = CrossCompiler.compile(tempAsm.toString, tempExe.toString())
        assert(compileExitCode == 0, "Cross Compilation Failed")

        val (output, exitCode) = Qemu.run(tempExe.toString(), List())
        assert(exitCode == 0)
    }

    def assertPrintOutput(assembly: String, output: String): Unit = {
        val tempAsm: Path = Files.createTempFile("asm-", ".s")
        writeToFile(tempAsm.toString(), assembly)
        val tempExe: Path = Files.createTempFile("exe-", "")

        val compileExitCode = CrossCompiler.compile(tempAsm.toString, tempExe.toString())
        assert(compileExitCode == 0, "Cross Compilation Failed")

        val (output_, exitCode) = Qemu.run(tempExe.toString(), List())
        assert(exitCode == 0)
        assertResult(true)(output_.contains(output))
    }

    it("should have main label") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            semantics.Skip()
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)
        val expect = ListBuffer(Global(GlobalLabel.main))

        assert(result.nonEmpty, "Generated assembly should not be empty")
        assertResult(true)(result.containsSlice(expect))
    }

    it("should generate functions") {
        val fun = Fun(
          isPublic = false,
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
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)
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
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)
        val expect = ListBuffer(
          Move(
            if (RegisterCtx.allCallerSavedGeneral.isEmpty) calcReg1
            else RegisterCtx.allCallerSavedGeneral(0),
            Imm(5)
          )
        )

        assertResult(true)(result.containsSlice(expect))
    }

    it("should call the generated functions") {
        val fun = Fun(
          isPublic = false,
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
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)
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
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val regCtx: RegisterCtx = RegisterCtx()
        val offset = CodeGenerator.mapVarToMem(waccCode.main)(varToMem)

        assert(varToMem.contains(Id("x", IntST)))
        assert(varToMem.contains(Id("y", CharST)))
        assert(varToMem.contains(Id("z", BoolST)))
        assert(offset % 16 == 0, "should be 16-byte aligned.")
    }

    it("should be able to generate functions without parameters") {
        // some arguments should be pushed to the stack.
        val fun = Fun(
          isPublic = false,
          retT = IntST,
          name = Id("fivePlusFive", IntST),
          params = List(),
          body = NonEmptyList.of(Return(semantics.Add(IntL(5), IntL(5), IntST)))
        )

        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              semantics.FunCall(Id("fivePlusFive", IntST), List(), IntST)
            )
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should be able to generate functions with maximum parameters") {

        val fun = Fun(
          isPublic = false,
          retT = IntST,
          name = Id("bigAdd", IntST),
          params = List(
            Parameter(IntST, Id("a", IntST)),
            Parameter(IntST, Id("b", IntST)),
            Parameter(IntST, Id("c", IntST)),
            Parameter(IntST, Id("d", IntST)),
            Parameter(IntST, Id("e", IntST)),
            Parameter(IntST, Id("f", IntST)),
            Parameter(IntST, Id("g", IntST)),
            Parameter(IntST, Id("h", IntST)),
            Parameter(IntST, Id("i", IntST)),
            Parameter(IntST, Id("j", IntST)),
            Parameter(IntST, Id("k", IntST)),
            Parameter(IntST, Id("l", IntST)),
            Parameter(IntST, Id("m", IntST)),
            Parameter(IntST, Id("n", IntST)),
            Parameter(IntST, Id("o", IntST)),
            Parameter(IntST, Id("p", IntST))
          ),
          body = NonEmptyList.of(Return(semantics.Add(IntL(5), IntL(5), IntST)))
        )

        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              semantics.FunCall(
                Id("bigAdd", IntST),
                List(
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1),
                  IntL(1)
                ),
                IntST
              )
            )
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertResult(7)(
          result.filter {
              case Store(w: WReg, Mem(SP, Some(Imm(_: Int)))) => true
              case _                                          => false
          }.size
        )

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should not have variables that shadow a seperate scope") {
        // some arguments should be pushed to the stack.
        val fun = Fun(
          isPublic = false,
          retT = StringST,
          name = Id("five", StringST),
          params = List(),
          body = NonEmptyList.of(
            VarDeclaration(
              StringST,
              Id("x", StringST),
              StringL("test")
            ),
            Return(Id("x", StringST))
          )
        )

        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              IntL(6)
            ),
            VarDeclaration(
              IntST,
              Id("y", StringST),
              semantics.FunCall(Id("five", StringST), List(), StringST)
            )
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        // through checking the assembly compiles,
        // we know its using the correct x since the type is correct
        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should handle the case for deeply nested conditionals and loops") {
        def cond(e: Stmts): Stmts = NonEmptyList.of(If(BoolL(true), e, e))

        val waccCode = Program(
          List(),
          cond(
            cond(
              cond(
                cond(
                  cond(cond(cond(NonEmptyList.of(VarDeclaration(IntST, Id("x", IntST), IntL(5))))))
                )
              )
            )
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should handle recursive functions") {
        // fibonacci or factorial
        val fun = Fun(
          isPublic = false,
          retT = IntST,
          name = Id("fiveRecurse", IntST),
          params = List(Parameter(IntST, Id("n", IntST))),
          body = NonEmptyList.of(
            If(
              Eq(Id("n", IntST), IntL(5), BoolST),
              NonEmptyList.of(
                Return(Id("n", IntST))
              ),
              NonEmptyList.of(
                VarDeclaration(
                  IntST,
                  Id("x", IntST),
                  semantics.FunCall(
                    Id("fiveRecurse", IntST),
                    List(semantics.Add(Id("n", IntST), IntL(1), IntST)),
                    IntST
                  )
                ),
                Return(Id("x", IntST))
              )
            )
          )
        )

        val waccCode = Program(
          List(
            fun
          ),
          NonEmptyList.of(
            VarDeclaration(
              IntST,
              Id("x", IntST),
              semantics.FunCall(
                Id("fiveRecurse", IntST),
                List(IntL(0)),
                IntST
              )
            )
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should be able to handle large numbers of local variables") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            // more variables than registers tests that we correctly use stack
            VarDeclaration(IntST, Id("x1", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x2", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x3", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x4", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x5", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x6", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x7", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x8", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x9", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x10", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x11", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x12", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x13", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x14", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x15", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x16", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x17", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x18", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x19", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x20", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x21", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x22", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x23", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x24", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x25", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x26", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x27", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x28", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x29", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x30", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x31", IntST), IntL(10)),
            VarDeclaration(IntST, Id("x32", IntST), IntL(10))
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should be able to create nested pairs") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p1", PairST(IntST, IntST)),
              PairL(IntL(1), IntL(2), PairST(IntST, IntST))
            ),
            VarDeclaration(
              IntST,
              Id("x", IntST),
              IntL(4)
            ),
            VarDeclaration(
              PairST(IntST, ?),
              Id("p2", PairST(IntST, ?)),
              PairL(Id("x", IntST), Id("p1", PairST(IntST, IntST)), PairST(IntST, ?))
            )
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should have correct pairElem assignments") {
        // check if the values changein fst and snd
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p1", PairST(IntST, IntST)),
              PairL(IntL(1), IntL(2), PairST(IntST, IntST))
            ),
            Assign(
              FstPairElem(Id("p1", PairST(IntST, IntST)), IntST),
              IntL(4)
            ),
            Assign(
              SndPairElem(Id("p1", PairST(IntST, IntST)), IntST),
              IntL(8)
            ),
            VarDeclaration(
              IntST,
              Id("x", IntST),
              FstPairElem(Id("p1", PairST(IntST, IntST)), IntST)
            ),
            VarDeclaration(
              IntST,
              Id("y", IntST),
              SndPairElem(Id("p1", PairST(IntST, IntST)), IntST)
            ),
            Print(false, Id("x", IntST)),
            Print(false, Id("y", IntST))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "48")
    }

    it("should have proper memory alignemnt in pairs") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(IntST, Id("x", IntST), IntL(1)),
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p", PairST(IntST, IntST)),
              PairL(IntL(1), IntL(2), PairST(IntST, IntST))
            )
          )
        )
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val regCtx: RegisterCtx = RegisterCtx()
        val offset = CodeGenerator.mapVarToMem(waccCode.main)(varToMem)

        assert(varToMem.contains(Id("x", IntST)))
        assert(varToMem.contains(Id("p", PairST(IntST, IntST))))
        assert(offset % 16 == 0, "should be 16-byte aligned.")
    }

    it("should be able to copy pairs") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p1", PairST(IntST, IntST)),
              PairL(IntL(1), IntL(2), PairST(IntST, IntST))
            ),
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p2", PairST(IntST, IntST)),
              NullPair(PairST(IntST, IntST))
            ),
            Assign(
              Id("p2", PairST(IntST, IntST)),
              Id("p1", PairST(IntST, IntST))
            ),
            VarDeclaration(
              IntST,
              Id("x", IntST),
              FstPairElem(Id("p2", PairST(IntST, IntST)), IntST)
            ),
            VarDeclaration(
              IntST,
              Id("y", IntST),
              SndPairElem(Id("p2", PairST(IntST, IntST)), IntST)
            ),
            Print(false, Id("x", IntST)),
            Print(false, Id("y", IntST))
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "12")
    }

    it("should be able to reuse the memory that was freed.") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairST(IntST, IntST),
              Id("p1", PairST(IntST, IntST)),
              PairL(IntL(1), IntL(2), PairST(IntST, IntST))
            ),
            Free(Id("p1", PairST(IntST, IntST))),
            Assign(
              Id("p1", PairST(IntST, IntST)),
              PairL(IntL(2), IntL(4), PairST(IntST, IntST))
            )
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should be able to handle an array of pairs") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              StringST,
              Id("y", PairST(StringST, StringST)),
              PairL(StringL("hello"), StringL("world"), StringST)
            ),
            VarDeclaration(
              StringST,
              Id("x", ArrayST(PairST(StringST, StringST))),
              ArrayL(List(Id("y", PairST(StringST, StringST))), ArrayST(PairST(StringST, StringST)))
            ),
            VarDeclaration(
              StringST,
              Id("z", StringST),
              FstPairElem(
                ArrayElem(
                  Id("x", ArrayST(PairST(StringST, StringST))),
                  List(IntL(0)),
                  PairST(StringST, StringST)
                ),
                StringST
              )
            ),
            Print(false, semantics.Id("z", StringST))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "hello")
    }

    it("should be able to handle 2D arrays") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              ArrayST(IntST),
              Id("x1", ArrayST(IntST)),
              ArrayL(List(IntL(1), IntL(2), IntL(3)), ArrayST(IntST))
            ),
            VarDeclaration(
              ArrayST(IntST),
              Id("x2", ArrayST(IntST)),
              ArrayL(List(IntL(4), IntL(5), IntL(6)), ArrayST(IntST))
            ),
            VarDeclaration(
              ArrayST(ArrayST(IntST)),
              Id("arr", ArrayST(ArrayST(IntST))),
              ArrayL(
                List(Id("x1", ArrayST(IntST)), Id("x2", ArrayST(IntST))),
                ArrayST(ArrayST(IntST))
              )
            )
          )
        )
        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertAssemblyCompiles(result.map(_.format()).mkString)
    }

    it("should be able to copy contents into another array") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              StringST,
              Id("x", ArrayST(CharST)),
              ArrayL(List(CharL('a'), CharL('b'), CharL('c')), StringST)
            ),
            VarDeclaration(
              StringST,
              Id("y", ArrayST(CharST)),
              Id("x", ArrayST(CharST))
            ),
            Print(false, semantics.Id("y", ArrayST(CharST)))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "abc")
    }

    it("should have changes in both arrays when one is aliased to another") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              StringST,
              Id("x", ArrayST(CharST)),
              ArrayL(List(CharL('a'), CharL('b'), CharL('c')), StringST)
            ),
            VarDeclaration(
              StringST,
              Id("y", ArrayST(CharST)),
              Id("x", ArrayST(CharST))
            ),
            Assign(
              ArrayElem(Id("x", ArrayST(CharST)), List(IntL(0)), CharST),
              CharL('d')
            ),
            Print(false, semantics.Id("y", ArrayST(CharST)))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "dbc")
    }

    it("should print char[] with PrintString") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              StringST,
              Id("x", ArrayST(CharST)),
              ArrayL(List(CharL('a'), CharL('b'), CharL('c')), StringST)
            ),
            Print(false, semantics.Id("x", ArrayST(CharST)))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "abc")
    }

    it("should handle strings being stored in pairs") {
        val waccCode = Program(
          List(),
          NonEmptyList.of(
            VarDeclaration(
              PairST(StringST, StringST),
              Id("x", PairST(StringST, StringST)),
              PairL(
                StringL("hello"),
                StringL("world"),
                PairST(StringST, StringST)
              )
            ),
            VarDeclaration(
              StringST,
              Id("y", StringST),
              FstPairElem(Id("x", PairST(StringST, StringST)), StringST)
            ),
            VarDeclaration(
              StringST,
              Id("z", StringST),
              SndPairElem(Id("x", PairST(StringST, StringST)), StringST)
            ),
            Print(false, Id("y", StringST)),
            Print(false, Id("z", StringST))
          )
        )

        val result = codeGenerator.generateAssembly(waccCode, isMain = true)

        assertPrintOutput(result.map(_.format()).mkString, "helloworld")
    }
}

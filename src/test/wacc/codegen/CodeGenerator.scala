package wacc.backend.codegen

import org.scalatest.funspec.AnyFunSpec
import cats.data.NonEmptyList
import scala.collection.mutable.ListBuffer

import wacc.backend.codegen.*
import wacc.backend.codegen.Add
import wacc.frontend.semantics.*
import wacc.frontend.semantics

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

    it("lvalue id gets correct command") {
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

        // expect is just the assembly associated to the test, not the entire program assembly
        val expect = ListBuffer(Load(X9, Mem(FP, Imm(-4))))

        print(result)

        assertResult(true)(result.containsSlice(expect))
    }

    it("lvalue pair gets correct location") {
        val waccCode = Program(
            List(),
            NonEmptyList.of(
                VarDeclaration(
                    PairST(IntST, IntST),
                    Id("x", PairST(IntST, IntST)),
                    PairL(IntL(5), IntL(5), PairST(IntST, IntST))
                ),
                Assign(FstPairElem(Id("x", PairST(IntST, IntST)), IntST), IntL(6))
            )
        )

        val result = codeGenerator.generateAssembly(waccCode)

        // expect is just the assembly associated to the test, not the entire program assembly
        val expect = ListBuffer(Load(X9, Mem(FP, Imm(-8))), LoadUnscaled(X9, Mem(X9, Imm(0))))

        print(result)

        assertResult(true)(result.containsSlice(expect))
    }

    it("lvalue array gets correct location") {
        val waccCode = Program(
            List(),
            NonEmptyList.of(
                VarDeclaration(
                    ArrayST(IntST),
                    Id("x", ArrayST(IntST)),
                    semantics.ArrayL(
                            List(
                                IntL(5),
                                IntL(5),
                                IntL(5)
                            ),
                        ArrayST(IntST)
                        )
                ),
                Assign(ArrayElem(Id("x", ArrayST(IntST)), List(IntL(0)), ArrayST(IntST)), IntL(6))
            )
        )

        // println("wacc code written")

        val arrayBoundsInstrs = ListBuffer(
                              Pop(X9),
                              Cmp(X10, Imm(0)),
                              CondSelect(X1, X10, X1, Cond.LT),
                              // Branch(LocalLabel("test"), Cond.LT), // TODO when indexOutOfBoundsLabel implemented
                              Load(W11, Mem(X9)),
                              Cmp(X10, X11),
                              CondSelect(X1, X10, X1, Cond.GT),
                              // Branch(LocalLabel("test"), Cond.GT), // TODO when indexOutOfBoundsLabel implemented
                              Add(X9, X9, Imm(IntST.size)),
                              Add(
                                X9,
                                X9,
                                ShiftedReg(
                                  X10,
                                  Shift.LSL,
                                  Imm(Integer.numberOfTrailingZeros(IntST.size))
                                )
                              )
                            )


        // println("arrayBoundInstrs written")

        val result = codeGenerator.generateAssembly(waccCode)

        // expect is just the assembly associated to the test, not the entire program assembly
        val expect = ListBuffer(LoadUnscaled(X9, Mem(FP, Imm(16)))) ++ arrayBoundsInstrs ++ ListBuffer(Move(X9, X9))

        print(result)

        assertResult(true)(result.containsSlice(expect))
    }
}
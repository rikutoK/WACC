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

    // commented out until implementation finalised

    // it("lvalue id gets correct command") {
    //     val waccCode = Program(
    //       List(),
    //       NonEmptyList.of(
    //         VarDeclaration(
    //           IntST,
    //           Id("x", IntST),
    //           IntL(5)
    //         )
    //       )
    //     )

    //     val result = codeGenerator.generateAssembly(waccCode)

    //     // expect is just the assembly associated to the test, not the entire program assembly
    //     val expect = ListBuffer(Load(XReg(9), Mem(FP, Imm(-4))))

    //     print(result)

    //     assertResult(true)(result.containsSlice(expect))
    // }

    // // it("lvalue pair gets correct location") {
    // //     val waccCode = Program(
    // //       List(),
    // //       NonEmptyList.of(
    // //         VarDeclaration(
    // //           PairST(IntST, IntST),
    // //           Id("x", PairST(IntST, IntST)),
    // //           PairL(IntL(5), IntL(5), PairST(IntST, IntST))
    // //         ),
    // //         Assign(FstPairElem(Id("x", PairST(IntST, IntST)), IntST), IntL(6))
    // //       )
    // //     )

    // //     val result = codeGenerator.generateAssembly(waccCode)

    // //     // expect is just the assembly associated to the test, not the entire program assembly
    // //     val expect = ListBuffer(
    // //       Cmp(XReg(9), XZR),
    // //       // TODO Branch(NullError.label, Cond.EQ),
    // //       Load(XReg(9), Mem(XReg(9), Imm(0)))
    // //     )

    // //     print(result)

    // //     assertResult(true)(result.containsSlice(expect))
    // // }

    // // it("lvalue array gets correct location") {
    // //     val waccCode = Program(
    // //       List(),
    // //       NonEmptyList.of(
    // //         VarDeclaration(
    // //           ArrayST(IntST),
    // //           Id("x", ArrayST(IntST)),
    // //           semantics.ArrayL(
    // //             List(
    // //               IntL(5),
    // //               IntL(5),
    // //               IntL(5)
    // //             ),
    // //             ArrayST(IntST)
    // //           )
    // //         ),
    // //         Assign(ArrayElem(Id("x", ArrayST(IntST)), List(IntL(0)), ArrayST(IntST)), IntL(6))
    // //       )
    // //     )

    // //     // println("wacc code written")

    // //     val arrayBoundsInstrs = ListBuffer(
    // //       Pop(XReg(9)),
    // //       Cmp(XReg(10), Imm(0)),
    // //       // If index < 0 bounds move index to XReg(1 for function call
    // //       CondSelect(XReg(1), XReg(10), XReg(1), Cond.LT),
    // //       Branch(PredefinedLabel("_indexOutOfBoundsError"), Cond.LT),
    // //       Load(WReg(11), Mem(XReg(9))), // Load array size to W11
    // //       Cmp(XReg(10), XReg(11)),
    // //       // If index >= size move index to XReg(1 for function call
    // //       CondSelect(XReg(1), XReg(10), XReg(1), Cond.GT),
    // //       Branch(PredefinedLabel("_indexOutOfBoundsError"), Cond.GT),
    // //       // Move 4 bytes to account for size
    // //       Add(XReg(9), XReg(9), Imm(IntST.size)),
    // //       // XReg(9 = XReg(9 + XReg(10 * size of type
    // //       Add(
    // //         XReg(9),
    // //         XReg(9),
    // //         ShiftedReg(
    // //           XReg(10),
    // //           Shift.LSL,
    // //           Imm(Integer.numberOfTrailingZeros(IntST.size))
    // //         )
    // //       )
    // //     )

    // //     // println("arrayBoundInstrs written")

    // //     val result = codeGenerator.generateAssembly(waccCode)

    // //     // expect is just the assembly associated to the test, not the entire program assembly
    // //     val expect = ListBuffer(
    // //       LoadUnscaled(XReg(9), Mem(FP, Imm(-8))),
    // //       Move(XReg(10), Imm(0))
    // //     ) ++ arrayBoundsInstrs ++ ListBuffer(Move(XReg(9), XReg(9)))

    // //     print(result)

    // //     assertResult(true)(result.containsSlice(expect))
    // // }
}

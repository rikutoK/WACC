package wacc.backend.codegen

import org.scalatest.funspec.AnyFunSpec

class AssemblyTest extends AnyFunSpec {
    describe("expects correct repr() of") {
        it("branch") {
            implicit val branchCtx = BranchCtx(GlobalLabel.main)
            val branch1 = Branch(BranchLabel())
            assert(branch1.repr() == "b .L0")
            val branch2 = Branch(BranchLabel(), Cond.EQ)
            assert(branch2.repr() == "b.eq .L1")
        }

        it("add") {
            val add = Add(X0, X1, ShiftedImm(Imm16(16), Shift.LSL, Imm16(12)))
            assert(add.repr() == "add x0, x1, #16, LSL #12")
        }
    }
}

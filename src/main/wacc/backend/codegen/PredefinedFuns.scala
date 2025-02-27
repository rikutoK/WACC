package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

sealed trait PredefinedFun {
    val name: String
    protected val label: PredefinedLabel = PredefinedLabel(name)
    private var isDeclared: Boolean = false
    def label(using predefinedFuns: CodeGenerator.PredefinedFuns): PredefinedLabel = {
        if (!isDeclared) {
            isDeclared = true
            predefinedFuns += this
        }
        label
    }
    def instructions(using CodeGenerator.PredefinedFuns): ListBuffer[Instruction]
}

sealed abstract class PredefinedRead(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(retReg, LR, MemPre(SP, Imm(-16))),
          Move(argRegs(1), SP),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.scanf),
          LoadPair(retReg, LR, MemPost(SP, Imm(16))),
          Return
        )
}

case object ReadInt extends PredefinedRead("readi", "%d")
case object ReadChar extends PredefinedRead("readc", " %c")

sealed abstract class PredefinedPrint(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm(-16))),
          Move(argRegs(1), retReg),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.printf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm(16))),
          Return
        )
}
case object PrintInt extends PredefinedPrint("printi", "%d")
case object PrintChar extends PredefinedPrint("printc", "%c")
case object PrintPointer extends PredefinedPrint("printp", "%p")

case object PrintString extends PredefinedFun {
    val name = "prints"
    val ctx = StringLabelCtx(name)
    val specifier = "%*.s"
    val specifierLabel = StrLabel(specifier)(ctx)

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm(-16))),
          Move(argRegs(2), retReg),
          LoadUnscaled(argRegs(1).toW, Mem(retReg, Imm(-4))),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.scanf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm(16))),
          Return
        )
}

case object Println extends PredefinedFun {
    val name = "println"
    val ctx = StringLabelCtx(name)
    val strValue = ""
    val strLabel = StrLabel(strValue)(ctx)

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm(-16))),
          Move(argRegs(1), SP),
          Address(retReg, strLabel),
          Call(GlobalLabel.puts),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm(16))),
          Return
        )
}

case object Malloc extends PredefinedFun {
    val name = "malloc"
    def instructions(using CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      StorePair(LR, XZR, MemPre(SP, Imm(-16))),
      Call(GlobalLabel.malloc),
      CmpBranchZero(retReg, OutOfMemoryError.label),
      LoadPair(LR, XZR, MemPost(SP, Imm(16))),
      Return
    )
}

case object FreePair extends PredefinedFun {
    val name = "freepair"
    def instructions(using CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      StorePair(LR, XZR, MemPre(SP, Imm(-16))),
      CmpBranchZero(retReg, NullError.label),
      Call(GlobalLabel.free),
      LoadPair(LR, XZR, MemPost(SP, Imm(16))),
      Return
    )
}

sealed abstract class PredefinedError(val name: String, msg: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val msgLabel = StrLabel(s"fatal error: $msg\n")(ctx)

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Address(retReg, msgLabel),
          Call(PrintString.label),
          Move(retReg, Imm(-1)),
          Call(GlobalLabel.exit)
        )
}

case object OutOfMemoryError extends PredefinedError("outOfMemoryError", "out of memory")
case object OutOfBoundsError extends PredefinedError("outOfBoundsError", "out of bounds")
case object NullError extends PredefinedError("nullError", "null pair dereferenced or freed")
case object OverflowError
    extends PredefinedError("overflowError", "integer overflow or underflow occurred")
case object ZeroDivisionError
    extends PredefinedError("zeroDivisionError", "division or modulo by zero")

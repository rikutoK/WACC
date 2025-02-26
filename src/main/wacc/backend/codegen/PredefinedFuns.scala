package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

sealed trait PredefinedFun {
    val name: String
    protected val label: PredefinedLabel = PredefinedLabel(name)
    private var isDeclared: Boolean = false
    def label(implicit predefinedFuns: CodeGenerator.PredefinedFuns): PredefinedLabel = {
        if (!isDeclared) {
            isDeclared = true
            predefinedFuns += this
        }
        label
    }
    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns): ListBuffer[Instruction]
}

sealed abstract class PredefinedRead(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)

    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(X0, LR, MemPre(SP, Imm16(-16))),
          Move(X1, SP),
          Address(X0, specifierLabel),
          Call(GlobalLabel.scanf),
          LoadPair(X0, LR, MemPost(SP, Imm16(16))),
          Return
        )
}

case object ReadInt extends PredefinedRead("readi", "%d")
case object ReadChar extends PredefinedRead("readc", " %c")

sealed abstract class PredefinedPrint(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)

    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm16(-16))),
          Move(X1, X0),
          Address(X0, specifierLabel),
          Call(GlobalLabel.printf),
          Move(X0, Imm16(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm16(16))),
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

    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm16(-16))),
          Move(X2, X0),
          LoadUnscaled(W1, MemImm(X0, Imm16(-4))),
          Address(X0, specifierLabel),
          Call(GlobalLabel.scanf),
          Move(X0, Imm16(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm16(16))),
          Return
        )
}

case object Println extends PredefinedFun {
    val name = "println"
    val ctx = StringLabelCtx(name)
    val strValue = ""
    val strLabel = StrLabel(strValue)(ctx)

    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm16(-16))),
          Move(X1, SP),
          Address(X0, strLabel),
          Call(GlobalLabel.puts),
          Move(X0, Imm16(0)),
          Call(GlobalLabel.fflush),
          LoadPair(LR, XZR, MemPost(SP, Imm16(16))),
          Return
        )
}

case object Malloc extends PredefinedFun {
    val name = "malloc"
    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      StorePair(LR, XZR, MemPre(SP, Imm16(-16))),
      Call(GlobalLabel.malloc),
      CmpBranchZero(X0, OutOfMemoryError.label),
      LoadPair(LR, XZR, MemPost(SP, Imm16(16))),
      Return
    )
}

case object FreePair extends PredefinedFun {
    val name = "freepair"
    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      StorePair(LR, XZR, MemPre(SP, Imm16(-16))),
      CmpBranchZero(X0, NullError.label),
      Call(GlobalLabel.free),
      LoadPair(LR, XZR, MemPost(SP, Imm16(16))),
      Return
    )
}

sealed abstract class PredefinedError(val name: String, msg: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val msgLabel = StrLabel(s"fatal error: $msg\n")(ctx)

    def instructions(implicit predefinedFuns: CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Address(X0, msgLabel),
          Call(PrintString.label),
          Move(X0, Imm16(-1)),
          Call(GlobalLabel.exit)
        )
}

case object OutOfMemoryError
    extends PredefinedError("outOfMemoryError", "out of memory")
case object OutOfBoundsError
    extends PredefinedError("outOfBoundsError", "out of bounds")
case object NullError
    extends PredefinedError("nullError", "null pair dereferenced or freed")
case object OverflowError
    extends PredefinedError("overflowError", "integer overflow or underflow occurred")
case object ZeroDivisionError
    extends PredefinedError("zeroDivisionError", "division or modulo by zero")

package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

sealed trait PredefinedFun {
    val name: String
    protected lazy val label: PredefinedLabel = PredefinedLabel(name)
    val dependencies: Set[PredefinedFun]
    protected lazy val actualDependencies: Set[PredefinedFun] =
        Set(this) ++ dependencies.flatMap(_.actualDependencies)
    def label(using predefinedFuns: CodeGenerator.PredefinedFuns): PredefinedLabel = {
        predefinedFuns ++= actualDependencies
        label
    }
    def instructions(using CodeGenerator.PredefinedFuns): ListBuffer[Instruction]
}

sealed trait PredefinedRead(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)
    val dependencies = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Push(LR, retReg),
          Move(argRegs(1), SP),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.scanf),
          Pop(LR, retReg),
          Return
        )
}

case object ReadInt extends PredefinedRead("readi", "%d")
case object ReadChar extends PredefinedRead("readc", " %c")

sealed trait PredefinedPrint(val name: String, specifier: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val specifierLabel = StrLabel(specifier)(ctx)
    val dependencies = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Push(LR, XZR),
          Move(argRegs(1), retReg),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.printf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          Pop(LR, XZR),
          Return
        )
}
case object PrintInt extends PredefinedPrint("printi", "%d")
case object PrintChar extends PredefinedPrint("printc", "%c")
case object PrintPointer extends PredefinedPrint("printp", "%p")

case object PrintString extends PredefinedFun {
    val name = "prints"
    val ctx = StringLabelCtx(name)
    val specifier = "%.*s"
    val specifierLabel = StrLabel(specifier)(ctx)
    val dependencies = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          StorePair(LR, XZR, MemPre(SP, Imm(-16))),
          Move(argRegs(2), retReg),
          LoadUnscaled(argRegs(1).toW, Mem(retReg, Imm(-4))),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.printf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          Pop(LR, XZR),
          Return
        )
}

case object PrintBool extends PredefinedFun {
    val name = "pritnb"
    val ctx = StringLabelCtx(name)
    given branchCtx: BranchCtx = new BranchCtx(this.label)
    val falseStr = StrLabel("false")(ctx)
    val trueStr = StrLabel("true")(ctx)
    val specifier = "%.*s"
    val specifierLabel = StrLabel(specifier)(ctx)
    val falseBranch = BranchLabel()(branchCtx)
    val trueBranch = BranchLabel()(branchCtx)
    val dependencies = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Push(LR, XZR),
          Cmp(retReg, Imm(0)),
          Branch(trueBranch, Cond.NE),
          Address(argRegs(2), falseStr),
          Branch(falseBranch),
          DefLabel(trueBranch),
          Address(argRegs(2), trueStr),
          DefLabel(falseBranch),
          LoadUnscaled(argRegs(1).toW, Mem(argRegs(2), Imm(-4))),
          Address(retReg, specifierLabel),
          Call(GlobalLabel.printf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          Pop(LR, XZR),
          Return
        )
}

case object Println extends PredefinedFun {
    val name = "println"
    val ctx = StringLabelCtx(name)
    val strValue = ""
    val strLabel = StrLabel(strValue)(ctx)
    val dependencies = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Push(LR, XZR),
          Move(argRegs(1), SP),
          Address(retReg, strLabel),
          Call(GlobalLabel.puts),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          Pop(LR, XZR),
          Return
        )
}

case object Malloc extends PredefinedFun {
    val name = "malloc"
    val dependencies = Set(OutOfMemoryError)

    def instructions(using CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      Push(LR, XZR),
      Call(GlobalLabel.malloc),
      CmpBranchZero(retReg, OutOfMemoryError.label),
      Pop(LR, XZR),
      Return
    )
}

case object FreePair extends PredefinedFun {
    val name = "freepair"
    val dependencies = Set(NullError)

    def instructions(using CodeGenerator.PredefinedFuns) = ListBuffer(
      DefLabel(label),
      Push(LR, XZR),
      CmpBranchZero(retReg, NullError.label),
      Call(GlobalLabel.free),
      Pop(LR, XZR),
      Return
    )
}

sealed trait PredefinedError(val name: String, msg: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val msgLabel = StrLabel(s"fatal error: $msg\n")(ctx)
    val dependencies: Set[PredefinedFun] = Set(PrintString)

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
case object IndexOutOfBoundsError
    extends PredefinedError("indexOutOfBoundsError", "array index is out of bounds")
case object NullError extends PredefinedError("nullError", "null pair dereferenced or freed")
case object OverflowError
    extends PredefinedError("overflowError", "integer overflow or underflow occurred")
case object ZeroDivisionError
    extends PredefinedError("zeroDivisionError", "division or modulo by zero")

sealed trait ErrorWithArg(val name: String, format: String) extends PredefinedFun {
    val ctx = StringLabelCtx(name)
    val msgLabel = StrLabel(s"fatal error: $format\n")(ctx)
    val dependencies: Set[PredefinedFun] = Set()

    def instructions(using CodeGenerator.PredefinedFuns) =
        ctx.generateLiterals() ++ ListBuffer(
          DefLabel(label),
          Address(retReg, msgLabel),
          Call(GlobalLabel.printf),
          Move(retReg, Imm(0)),
          Call(GlobalLabel.fflush),
          Move(retReg, Imm(-1)),
          Call(GlobalLabel.exit)
        )
}

case object OutOfBoundsError
    extends ErrorWithArg("outOfBoundsError", "array index %d out of bounds")
case object BadCharError extends ErrorWithArg("badCharError", "int %d is not ascii character 0-127")

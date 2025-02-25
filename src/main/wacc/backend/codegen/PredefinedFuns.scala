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
    val instructions: ListBuffer[Instruction]
}

case object ReadInt extends PredefinedFun {
    val name = "readi"
    val ctx = StringLabelCtx(name)
    val specifierValue = "%d"
    val specifierLabel = StrLabel(specifierValue)(ctx)

    val instructions = ctx.generateLiterals() ++
        ListBuffer(
          DefLabel(label),
          StorePair(X0, LR, MemPre(SP, Imm16(-16))),
          Move(X1, SP),
          Address(X0, specifierLabel),
          Branch(GlobalLabel.scanf),
          LoadPair(X0, LR, MemPost(SP, Imm16(16))),
          Return
        )
}

case object ReadChar extends PredefinedFun {
    val name = "readc"
    val instructions: ListBuffer[Instruction] = ???
}

case object PrintInt extends PredefinedFun {
    val name = "printi"
    val instructions: ListBuffer[Instruction] = ???
}

case object PrintlnInt extends PredefinedFun {
    val name = "printlni"
    val instructions: ListBuffer[Instruction] = ???
}

case object PrintString extends PredefinedFun {
    val name = "prints"
    val instructions: ListBuffer[Instruction] = ???
}

case object PrintlnString extends PredefinedFun {
    val name = "printlns"
    val instructions: ListBuffer[Instruction] = ???
}

case object Malloc extends PredefinedFun {
    val name = "malloc"
    val instructions: ListBuffer[Instruction] = ???
}

case object OutOfMemoryError extends PredefinedFun {
    val name = "outOfMemoryError"
    val instructions: ListBuffer[Instruction] = ???
}

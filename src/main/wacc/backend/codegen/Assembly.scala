package wacc.backend.codegen

import scala.collection.mutable.ListBuffer

// string representation of an object
sealed trait Representable {
    def repr(): String
}

// gives the repr() padding and newlines.
sealed trait Formattable extends Representable {
    val tabs: Int
    def format(): String = ("\t" * tabs) + repr() + "\n"
}

private class IntRepresentable(val value: Int) extends Representable {
    def repr(): String = value.toString
}

private class StringRepresentable(val value: String) extends Representable {
    def repr(): String = s"\"$value\""
        .replace("\n", "\\n")
        .replace("\t", "\\t")
        .replace("\b", "\\b")
}

// Memory access modes pre-index, post-index and offset
sealed trait MemOperand extends Representable

// Register, immediates, extended registers, shifted immediates and lower 12 btis of the labels
sealed trait Operand extends Representable

// Either register or stack address i.e. [FP, #-16]

sealed trait RegOrMem extends Representable

sealed trait Reg extends RegOrMem with Operand {
    val size: Int
    def repr(): String = this.toString().toLowerCase()
}

case class Imm(imm: Int) extends Operand {
    def repr(): String = s"#$imm"
}
object Imm {
    def apply(b: Boolean): Imm = Imm(if (b) 1 else 0)
    def apply(c: Character): Imm = Imm(c.toInt)
}

extension (imm: Int) {
    def fitsInSigned(bits: Int): Boolean =
        val min = -(1 << (bits - 1)) // -2^(N-1)
        val max = (1 << (bits - 1)) - 1 // 2^(N-1) - 1
        min <= imm && imm <= max

    def fitsInUnSigned(bits: Int): Boolean =
        0 <= imm && imm < (1 << bits)
}

// Sign extended registers
case class ExtendedReg(reg: Reg, ext: Extension) extends Operand {
    def repr(): String = s"${reg.repr()}, ${ext.repr()}"
}

enum Extension extends Representable {
    case sxtw, uxtw
    def repr(): String = this.toString()
}

// Shifted immediates
case class ShiftedImm(imm: Imm, shift: Shift, shiftBy: Imm) extends Operand {
    // TODO some accept 12 bits whilst others accept 16
    require {
        val Imm(v) = shiftBy
        v == 0 || v == 12 || v == 16
    }
    def repr(): String = s"${imm.repr()}, ${shift.repr()} ${shiftBy.repr()}"
}

case class ShiftedReg(reg: Reg, shift: Shift, shiftBy: Imm) extends Operand {
    // TODO require shift to be the same size as reg size
    def repr(): String = s"${reg.repr()}, ${shift.repr()} ${shiftBy.repr()}"
}

enum Shift extends Representable {
    case LSL
    def repr(): String = this.toString()
}

// Instructions
sealed trait Instruction(mnemonic: String) extends Formattable, Product {
    val tabs = 1 // default for most instructions
    lazy val args: List[Representable] = productIterator.collect {
        case r: Representable => r
        case i: Int           => IntRepresentable(i)
        case s: String        => StringRepresentable(s)
    }.toList

    def repr(): String = args match {
        case Nil => s"$mnemonic"
        case _   => s"$mnemonic ${args.map(_.repr()).mkString(", ")}"
    }
}

case object Data extends Instruction(".data") {
    override val tabs = 0
}

case object Text extends Instruction(".text") {
    override val tabs = 0
}

case class Global(label: GlobalLabel) extends Instruction(".global") {
    override val tabs = 0
}

case class Word(length: Int) extends Instruction(".word") {
    override val tabs = 0
}

case class Align(byte: Int) extends Instruction(".align") {
    override val tabs = 0
}

case class StringData(data: String) extends Instruction(".asciz")

case class Address(dst: Reg, label: Label) extends Instruction("adr")

case class AdressPage(dst: Reg, label: Label) extends Instruction("adrp")

case object Return extends Instruction("ret")

/* ----------------------------Move Instructions----------------------------- */

case class Move(dst: Reg, src: Operand) extends Instruction("mov")
object Move {
    /* Move can only hold 16 bit immediates so shifts must be used for large values */
    def moveImmediate(imm: Int, dst: Reg): ListBuffer[Instruction] = {
        val upperMask = 0xffff0000
        val lowerMask = 0x0000ffff

        if ((imm & upperMask) == 0) {
            ListBuffer(Move(dst, Imm(imm & lowerMask)))
        } else {
            ListBuffer(
              MoveWithZero(dst, ShiftedImm(Imm((imm >> 16) & lowerMask), Shift.LSL, Imm(16))),
              MoveWithKeep(dst, Imm(imm & lowerMask))
            )
        }
    }
}

case class MoveWithZero(dst: Reg, src: Operand) extends Instruction("movz")

case class MoveWithKeep(dst: Reg, src: Operand) extends Instruction("movk")

case class MoveNot(dst: Reg, src: Reg) extends Instruction("mvn")

/* ------------------------Load & Store Instructions------------------------- */

case class Load(dst: Reg, src: MemOperand) extends Instruction("ldr")

case class LoadUnscaled(dst: Reg, src: MemOperand) extends Instruction("ldur")

case class LoadPair(dst1: Reg, dst2: Reg, addr: MemOperand) extends Instruction("ldp")

object LoadSafe {
    def apply(dst: Reg, src: Mem): ListBuffer[Instruction] = (src: @unchecked) match {
        case Mem(_, Some(Imm(imm))) =>
            if (imm.fitsInUnSigned(12))
                ListBuffer(Load(dst, src))
            else if (imm.fitsInSigned(9))
                ListBuffer(LoadUnscaled(dst, src))
            else
                Move.moveImmediate(imm, X8) ++
                    ListBuffer(Load(dst, Mem(X8)))
    }
}

case class Store(src: Reg, dst: MemOperand) extends Instruction("str")

case class StoreUnscaled(dst: Reg, src: MemOperand) extends Instruction("stur")

case class StorePair(src1: Reg, src2: Reg, addr: MemOperand) extends Instruction("stp")

object StoreSafe {
    def apply(src: Reg, dst: Mem): ListBuffer[Instruction] = (dst: @unchecked) match {
        case Mem(_, Some(Imm(imm))) =>
            if (imm.fitsInUnSigned(12))
                ListBuffer(Store(src, dst))
            else if (imm.fitsInSigned(9))
                ListBuffer(StoreUnscaled(src, dst))
            else
                Move.moveImmediate(imm, X8) ++
                    ListBuffer(Store(src, Mem(X8)))
    }
}

object Push {
    def apply(reg: Reg): StorePair = StorePair(reg, XZR, MemPre(SP, Imm(-16)))
    def apply(reg1: Reg, reg2: Reg): StorePair = StorePair(reg1, reg2, MemPre(SP, Imm(-16)))
}

object Pop {
    def apply(reg: Reg): LoadPair = LoadPair(reg, XZR, MemPost(SP, Imm(16)))
    def apply(reg1: Reg, reg2: Reg): LoadPair = LoadPair(reg1, reg2, MemPost(SP, Imm(16)))
}

/* ---------------------------- Branch Instructions ------------------------- */

// minuend - subbtrahend
case class Cmp(minuend: Reg, subtrahend: Operand) extends Instruction("cmp")

case class CmpBranchZero(reg: Reg, label: Label) extends Instruction("cbz")

case class Cset(dst: Reg, cond: Cond) extends Instruction("cset")

case class CondSelect(dst: Reg, regTrue: Reg, regFalse: Reg, cond: Cond) extends Instruction("csel")

enum Cond {
    case EQ, NE, GT, GE, LT, LE, VS

    def repr(): String = this.toString().toLowerCase()
}

case class Branch private (label: Branchable, condition: Option[Cond])
    extends Instruction(condition.map(c => s"b.${c.repr()}").getOrElse("b")) {
    override lazy val args = List(label)
}
object Branch {
    def apply(label: Branchable): Branch = Branch(label, None)
    def apply(label: Branchable, condition: Cond): Branch =
        Branch(label, Some(condition))
}

case class Call(function: FunLabel) extends Instruction("bl")

/* ------------------------ Arithmetic Instructions ------------------------- */

case class Add(dst: Reg, op1: Reg, op2: Operand) extends Instruction("add")
object AddWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          Add(dst, op1, op2),
          Branch(OverflowError.label, Cond.VS) // TODO: Branch to overflow handler
        )
    }
}

case class Sub(dst: Reg, op1: Reg, op2: Operand) extends Instruction("sub")
object SubWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          Sub(dst, op1, op2),
          Branch(OverflowError.label, Cond.VS)
        )
    }
}

// Sign extended multiply
case class SMul(dst: Reg, op1: Reg, op2: Reg) extends Instruction("smul")
object MulWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Reg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          SMul(dst, op1, op2),
          Cmp(dst, ExtendedReg(dst, Extension.sxtw)), // TODO handle X and W reg
          Branch(OverflowError.label, Cond.NE)
        )
    }
}

case class SDiv(dst: Reg, op1: Reg, op2: Reg) extends Instruction("sdiv")
object DivWithZeroErr {
    def apply(dst: Reg, op1: Reg, op2: Reg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          Cmp(op2, Imm(0)),
          Branch(ZeroDivisionError.label, Cond.EQ),
          SDiv(dst, op1, op2)
        )
    }
}

object ModWithZeroErr {
    // DOES NOT WORK IF OP1 = OP2
    def apply(dst: Reg, op1: Reg, op2: Reg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          Cmp(op2, Imm(0)),
          Branch(ZeroDivisionError.label, Cond.EQ),
          Push(op1),
          Push(op2),
          SDiv(dst, op1, op2),
          Pop(op2),
          SMul(dst, dst, op2),
          Pop(op2)
        ) ++
            SubWithOverFlow(dst, dst, op2)
    }
}

case class Eor(dst: Reg, op1: Reg, op2: Operand) extends Instruction("eor")

case class Orr(dst: Reg, op1: Reg, op2: Operand) extends Instruction("orr")

case class And(dst: Reg, op1: Reg, op2: Operand) extends Instruction("and")

/* ------------------------- Memory Addressing Mode ------------------------- */

case class Mem private (reg: Reg, offset: Option[Operand]) extends MemOperand with RegOrMem {
    def repr(): String = offset match {
        case Some(operand) => s"[${reg.repr()}, ${operand.repr()}]"
        case None          => s"[${reg.repr()}]"
    }
}
object Mem {
    def apply(reg: Reg, offset: Operand): Mem = Mem(reg, Some(offset))
    def apply(reg: Reg): Mem = Mem(reg, None)
}

case class MemPre(reg: Reg, offset: Imm) extends MemOperand {
    def repr(): String = s"[${reg.repr()}, ${offset.repr()}]!"
}

case class MemPost(reg: Reg, offset: Imm) extends MemOperand {
    def repr(): String = s"[${reg.repr()}], ${offset.repr()}"
}

/* -------------------------------- Labels ---------------------------------- */

case class DefLabel(label: Label) extends Instruction(s"${label.repr()}:") {
    override val tabs: Int = 0
    override lazy val args: List[Representable] = List()
}

sealed trait Label extends MemOperand {
    val name: String
    override def repr(): String = name
}

case class Lower12Bits(label: Label) extends Operand {
    def repr(): String = s":lo12:${label.repr()}"
}

sealed trait Branchable extends Label
sealed trait FunLabel extends Branchable

case class BranchLabel private (name: String) extends Branchable
object BranchLabel {
    def apply()(implicit ctx: BranchCtx): BranchLabel = {
        val scopeStr = if ctx.scope == GlobalLabel.main then "" else ctx.scope.name
        val label = BranchLabel(s".L$scopeStr${ctx.counter}")
        ctx.counter += 1
        label
    }
}

case class LocalLabel private (name: String) extends FunLabel
object LocalLabel {
    def apply(name: String): LocalLabel = new LocalLabel(s"wacc_$name")
}

case class StrLabel private (name: String) extends Label
object StrLabel {
    def apply(literal: String)(implicit ctx: StringLabelCtx): StrLabel =
        ctx.getOrElseUpdate(literal, new StrLabel(s".L._${ctx.scope}_str${ctx.size}"))
}

case class GlobalLabel(name: String) extends FunLabel
object GlobalLabel {
    val main = GlobalLabel("main")
    val scanf = GlobalLabel("scanf")
    val printf = GlobalLabel("printf")
    val puts = GlobalLabel("puts")
    val fflush = GlobalLabel("fflush")
    val malloc = GlobalLabel("malloc")
    val free = GlobalLabel("free")
    val exit = GlobalLabel("exit")
}

case class PredefinedLabel private (name: String) extends FunLabel
object PredefinedLabel {
    def apply(name: String): PredefinedLabel = new PredefinedLabel(s"_$name")
}

sealed trait Reg64 extends Reg {
    val size = 8
}

// argument - caller
case object X0 extends Reg64
case object X1 extends Reg64
case object X2 extends Reg64
case object X3 extends Reg64
case object X4 extends Reg64
case object X5 extends Reg64
case object X6 extends Reg64
case object X7 extends Reg64

// indirect result - caller
case object X8 extends Reg64 // xr

// general purpose - caller
case object X9 extends Reg64
case object X10 extends Reg64
case object X11 extends Reg64
case object X12 extends Reg64
case object X13 extends Reg64
case object X14 extends Reg64
case object X15 extends Reg64

// "inter-procedural scratch" - special
case object X16 extends Reg64 // ip0
case object X17 extends Reg64 // ip1

// platform register - special
case object X18 extends Reg64 // pr

// general purpose - callee
case object X19 extends Reg64
case object X20 extends Reg64
case object X21 extends Reg64
case object X22 extends Reg64
case object X23 extends Reg64
case object X24 extends Reg64
case object X25 extends Reg64
case object X26 extends Reg64
case object X27 extends Reg64
case object X28 extends Reg64

// frame/base pointer - special
case object FP extends Reg64

// link register - special
case object LR extends Reg64

// stack pointer - special
case object SP extends Reg64

// zero register
case object XZR extends Reg64

sealed trait Reg32 extends Reg {
    val size = 4
}

// argument - caller
case object W0 extends Reg32
case object W1 extends Reg32
case object W2 extends Reg32
case object W3 extends Reg32
case object W4 extends Reg32
case object W5 extends Reg32
case object W6 extends Reg32
case object W7 extends Reg32

// indirect result - caller
case object W8 extends Reg32 // xr

// general purpose - caller
case object W9 extends Reg32
case object W10 extends Reg32
case object W11 extends Reg32
case object W12 extends Reg32
case object W13 extends Reg32
case object W14 extends Reg32
case object W15 extends Reg32

// "inter-procedural scratch" - special
case object W16 extends Reg32 // ip0
case object W17 extends Reg32 // ip1

// platform register - special
case object W18 extends Reg32 // pr

// general purpose - callee
case object W19 extends Reg32
case object W20 extends Reg32
case object W21 extends Reg32
case object W22 extends Reg32
case object W23 extends Reg32
case object W24 extends Reg32
case object W25 extends Reg32
case object W26 extends Reg32
case object W27 extends Reg32
case object W28 extends Reg32

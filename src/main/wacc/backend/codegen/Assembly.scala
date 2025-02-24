package wacc.backend.codegen

import scala.collection.mutable.ListBuffer
/*

 * enum class for registers
 * some argument class
    - register
    - immediate value
    - calculation ([sp - #16]!)
 * label class containing list of instr
 * instr class with corresponding arguments

 */

// string representation of an object
sealed trait Representable {
    def repr(): String
}

// gives the repr() padding and newlines.
sealed trait Formattable extends Representable {
    val tabs: Int
    def format(): String = ("\t" * tabs) + repr() + "\n"
}

sealed trait Argument extends Representable
sealed trait MemOperand extends Argument

sealed trait Shift extends Representable {
    val imm: Imm
}

// Instructions
sealed trait Instruction extends Formattable {
    val tabs = 1 // default for most instructions
}

case object Data extends Instruction {
    override val tabs = 0
    def repr(): String = ".data"
}

case object Text extends Instruction {
    override val tabs = 0
    def repr(): String = ".text"
}

case class Global(label: GlobalLabel) extends Instruction {
    override val tabs = 0
    def repr(): String = s".global ${label.repr()}"
}

case class Word(length: Int) extends Instruction {
    override val tabs = 0
    def repr(): String = s".word $length"
}

case class Align(byte: Int) extends Instruction {
    override val tabs = 0
    def repr(): String = s".align $byte"
}

case class StringData(data: String) extends Instruction {
    def repr(): String = s".asciz \"$data\""
}

case class Address(dst: Reg, label: Label) extends Instruction {
    def repr(): String = s"adr ${dst.repr()}, ${label.repr()}"
}

case class AdressPage(dst: Reg, label: Label) extends Instruction {
    def repr(): String = s"adrp ${dst.repr()}, ${label.repr()}"
}

case object Return extends Instruction {
    def repr(): String = "ret"
}

case object Exit extends Instruction {
    def repr(): String = "bl exit"
}

case class Move(dst: Argument, src: Argument) extends Instruction {
    def repr(): String = s"mov ${dst.repr()}, ${src.repr()}"
}
object Move {
    /* Move can only hold 16 bit immediates so shifts must be used for large values */
    def moveImmediate(imm: Int, dst: Reg): ListBuffer[Instruction] = {
        val upperMask = 0xffff0000
        val lowerMask = 0x0000ffff

        if ((imm & upperMask) == 0) {
            ListBuffer(Move(dst, Imm(imm & lowerMask)))
        } else {
            ListBuffer(
              MoveWithZero(dst, Imm((imm & lowerMask) >> 16), LogicalShiftLeft(Imm(16))),
              MoveWithKeep(dst, Imm(imm & upperMask))
            )
        }
    }
}

case class LogicalShiftLeft(val imm: Imm) extends Shift {
    override def repr(): String = s"LSL ${imm.repr()}"
}

case class MoveWithZero private (dst: Argument, src: Argument, shift: Option[Shift])
    extends Instruction {
    def repr(): String = {
        val shiftAsm = shift.map(s => s", ${s.repr()}").getOrElse("")
        s"movk ${dst.repr()}, ${src.repr()}$shiftAsm"
    }
}
object MoveWithZero {
    def apply(dst: Argument, src: Argument, shift: Shift): MoveWithZero =
        MoveWithZero(dst, src, Some(shift))
    def apply(dst: Argument, src: Argument): MoveWithZero =
        MoveWithZero(dst, src, None)
}

case class MoveWithKeep private (dst: Argument, src: Argument, shift: Option[Shift])
    extends Instruction {
    def repr(): String = {
        val shiftAsm = shift.map(s => s", ${s.repr()}").getOrElse("")
        s"movk ${dst.repr()}, ${src.repr()}$shiftAsm"
    }
}
object MoveWithKeep {
    def apply(dst: Argument, src: Argument, shift: Shift): MoveWithKeep =
        MoveWithKeep(dst, src, Some(shift))
    def apply(dst: Argument, src: Argument): MoveWithKeep =
        MoveWithKeep(dst, src, None)
}

case class MoveNot(dst: Reg, src: Reg) extends Instruction {
    def repr(): String = s"mvn ${dst.repr()}, ${src.repr()}"
}

case class Store(dst: Reg, src: MemOperand) extends Instruction {
    def repr(): String = s"str ${dst.repr()}, ${src.repr()}"
}

case class Load(dst: Reg, src: MemOperand) extends Instruction {
    def repr(): String = s"ldr ${dst.repr()}, ${src.repr()}"
}

case class LoadPair(dst1: Reg, dst2: Reg, addr: MemOperand) extends Instruction {
    def repr(): String = s"ldp ${dst1.repr()}, ${dst2.repr()}, ${addr.repr()}"
}

case class StorePair(src1: Reg, src2: Reg, addr: MemOperand) extends Instruction {
    def repr(): String = s"stp ${src1.repr()}, ${src2.repr()}, ${addr.repr()}"
}

object Push {
    def apply(reg: Reg): StorePair = StorePair(reg, XZR, MemPre(SP, Imm(16)))
    def apply(reg1: Reg, reg2: Reg): StorePair = StorePair(reg1, reg2, MemPre(SP, Imm(16)))
}

object Pop {
    def apply(reg: Reg): LoadPair = LoadPair(reg, XZR, MemPost(SP, Imm(16)))
    def apply(reg1: Reg, reg2: Reg): LoadPair = LoadPair(reg1, reg2, MemPost(SP, Imm(16)))
}

case class Call(label: FunLabel) extends Instruction {
    def repr(): String = s"bl ${label.repr()}"
}

enum Cond {
    case EQ, NE, GT, GE, LT, LE, VS

    def repr(): String = this.toString().toLowerCase()
}

case class Branch(label: Branchable, condition: Option[Cond] = None) extends Instruction {
    def repr(): String = condition match {
        case Some(c) => s"b.${c.repr()} ${label.repr()}"
        case None    => s"b ${label.repr()}"
    }
}

case class Add(dest: Reg, op1: Reg, op2: Argument) extends Instruction {
    def repr(): String = s"add ${dest.repr()}, ${op1.repr()}, ${op2.repr()}"
}
object AddWithOverFlow {
    def apply(dest: Reg, op1: Reg, op2: Argument): ListBuffer[Instruction] = {
        ListBuffer(
          Add(dest, op1, op2),
          Branch(???, Some(Cond.VS)) // TODO: Branch to overflow handler
        )
    }
}

case class Sub(dest: Reg, op1: Reg, op2: Argument) extends Instruction {
    def repr(): String = s"sub ${dest.repr()}, ${op1.repr()}, ${op2.repr()}"
}
object SubWithOverFlow {
    def apply(dest: Reg, op1: Reg, op2: Argument): ListBuffer[Instruction] = {
        ListBuffer(
          Sub(dest, op1, op2),
          Branch(???, Some(Cond.VS)) // TODO: Branch to overflow handler
        )
    }
}

case class EOR(dest: Reg, op1: Reg, op2: Argument) extends Instruction {
    def repr(): String = s"eor ${dest.repr()}, ${op1.repr()}, ${op2.repr()}"
}

case class DefLabel(label: Label) extends Instruction {
    override val tabs: Int = 0
    def repr(): String = s"${label.repr()}:"
}

// Arguments
case class Imm(v: Int) extends Argument {
    def repr(): String = s"#$v"
}
object Imm {
    def apply(b: Boolean): Imm = Imm(if (b) 1 else 0)
    def apply(c: Character): Imm = Imm(c.toInt)
}

case class MemImm private (r: Reg, v: Option[Imm]) extends MemOperand with Mem {
    def repr(): String =
        s"[${r.repr()}${v.map(s => s", ${s.repr()}").getOrElse("")}]"
}
object MemImm {
    def apply(r: Reg, v: Imm): MemImm = MemImm(r, Some(v))
    def apply(r: Reg): MemImm = MemImm(r, None)
}

case class MemPre(r: Reg, v: Imm) extends MemOperand {
    def repr(): String = s"[${r.repr()}, ${v.repr()}]!"
}

case class MemPost(r: Reg, v: Imm) extends MemOperand {
    def repr(): String = s"[${r.repr()}], ${v.repr()}"
}

sealed trait Label extends Argument {
    val name: String
    override def repr(): String = name
}

case class Lower12Bits(label: Label) extends Label {
    val name = s":lo12:${label.repr()}"
}

sealed trait Branchable extends Label
sealed trait FunLabel extends Branchable

case class BranchLabel private (name: String) extends Branchable
object BranchLabel {
    def apply()(implicit ctx: BranchCtx): BranchLabel = {
        val label = BranchLabel(s".L${ctx.counter}")
        ctx.counter += 1
        label
    }
}

case class LocalLabel private (name: String) extends FunLabel
object LocalLabel {
    def apply(name: String): LocalLabel = LocalLabel(s"wacc_$name")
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
    val free = GlobalLabel("free")
}

case class PredefinedLabel private (name: String) extends FunLabel
object PredefinedLabel {
    def apply(name: String): PredefinedLabel = PredefinedLabel(s"_$name")
}

sealed trait Mem extends Argument

// from lecture vid
sealed trait Reg extends Mem {
    def repr(): String = this.toString().toLowerCase()
}

// argument - caller
case object X0 extends Reg
case object X1 extends Reg
case object X2 extends Reg
case object X3 extends Reg
case object X4 extends Reg
case object X5 extends Reg
case object X6 extends Reg
case object X7 extends Reg

// indirect result - caller
case object X8 extends Reg // xr

// general purpose - caller
case object X9 extends Reg
case object X10 extends Reg
case object X11 extends Reg
case object X12 extends Reg
case object X13 extends Reg
case object X14 extends Reg
case object X15 extends Reg

// "inter-procedural scratch" - special
case object X16 extends Reg // ip0
case object X17 extends Reg // ip1

// platform register - special
case object X18 extends Reg // pr

// general purpose - callee
case object X19 extends Reg
case object X20 extends Reg
case object X21 extends Reg
case object X22 extends Reg
case object X23 extends Reg
case object X24 extends Reg
case object X25 extends Reg
case object X26 extends Reg
case object X27 extends Reg
case object X28 extends Reg

// frame/base pointer - special
case object FP extends Reg

// link register - special
case object LR extends Reg

// stack pointer - special
case object SP extends Reg

// zero register
case object XZR extends Reg

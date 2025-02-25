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

// Memory access modes pre-index, post-index and offset
sealed trait MemOperand extends Representable

// Register, immediates, extended registers, shifted immediates and lower 12 btis of the labels
sealed trait Operand extends Representable

// Either register or stack address i.e. [FP, #-16]
sealed trait Mem extends Representable

sealed trait Reg extends Mem with Operand {
    def repr(): String = this.toString().toLowerCase()
}

case class Imm16(imm: Int) extends Operand {
    require(0 <= imm && imm < (1 << 16), "Invalid 16 bit immediate")
    def repr(): String = s"#$imm"
}
object Imm16 {
    def apply(b: Boolean): Imm16 = Imm16(if (b) 1 else 0)
    def apply(c: Character): Imm16 = Imm16(c.toInt)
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
case class ShiftedImm(imm: Imm16, shift: Shift, shiftBy: Imm16) extends Operand {
    // TODO some accept 12 bits whilst others accept 16
    require{
        val Imm16(v) = shiftBy
        v == 0 || v == 12 || v == 16
    }
    def repr(): String = s"${imm.repr()}, ${shift.repr()} ${imm.repr()}"
}

enum Shift extends Representable {
    case LSL
    def repr(): String = this.toString()
}

// Instructions
sealed trait Instruction extends Formattable {
    val tabs = 1 // default for most instructions
    val mnemonic: String
    val args: List[Representable]

    def repr(): String = args match {
        case Nil => s"$mnemonic"
        case _   => s"$mnemonic ${args.map(_.repr()).mkString(", ")}"
    }
}

case object Data extends Instruction {
    override val tabs = 0
    val mnemonic: String = ".data"
    val args = Nil
}

case object Text extends Instruction {
    override val tabs = 0
    val mnemonic: String = ".text"
    val args = Nil
}

case class Global(label: GlobalLabel) extends Instruction {
    override val tabs = 0
    val mnemonic: String = ".global"
    val args = List(label)
}

// Convert int implicitely to a representable
private implicit class IntRepresentable(val value: Int) extends Representable {
  def repr(): String = value.toString
}

case class Word(length: Int) extends Instruction {
    override val tabs = 0
    val mnemonic: String = ".word"
    val args = List(length)
}

case class Align(byte: Int) extends Instruction {
    override val tabs = 0
    val mnemonic: String = ".align"
    val args = List(byte)
}

// Convert String implicitely to a representable
private implicit class StringRepresentable(val value: String) extends Representable {
  def repr(): String = s"\"$value\""
}

case class StringData(data: String) extends Instruction {
    val mnemonic: String = ".asciz"
    val args = List(data)
}

case class Address(dst: Reg, label: Label) extends Instruction {
    val mnemonic: String = "adr"
    val args = List(dst, label)
}

case class AdressPage(dst: Reg, label: Label) extends Instruction {
    val mnemonic: String = "adrp"
    val args = List(dst, label)
}

case object Return extends Instruction {
    val mnemonic: String = "ret"
    val args = Nil
}


/* ----------------------------Move Instructions----------------------------- */

case class Move(dst: Reg, src: Operand) extends Instruction {
    val mnemonic: String = "mov"
    val args = List(dst, src)
}
object Move {
    /* Move can only hold 16 bit immediates so shifts must be used for large values */
    def moveImmediate(imm: Int, dst: Reg): ListBuffer[Instruction] = {
        val upperMask = 0xffff0000
        val lowerMask = 0x0000ffff

        if ((imm & upperMask) == 0) {
            ListBuffer(Move(dst, Imm16(imm & lowerMask)))
        } else {
            ListBuffer(
              MoveWithZero(dst, ShiftedImm(Imm16((imm & upperMask) >> 16), Shift.LSL, Imm16(16))),
              MoveWithKeep(dst, Imm16(imm & lowerMask))
            )
        }
    }
}

case class MoveWithZero(dst: Reg, src: Operand)
    extends Instruction {
        val mnemonic: String = "movz"
        val args = List(dst, src)
}

case class MoveWithKeep(dst: Reg, src: Operand)
    extends Instruction {
        val mnemonic: String = "movk"
        val args = List(dst, src)
}

case class MoveNot(dst: Reg, src: Reg) extends Instruction {
    val mnemonic: String = "mvn"
    val args = List(dst, src)
}


/* ------------------------Load & Store Instructions------------------------- */

case class Store(dst: Reg, src: MemOperand) extends Instruction {
    val mnemonic: String = "str"
    val args = List(dst, src)
}

case class Load(dst: Reg, src: MemOperand) extends Instruction {
    val mnemonic: String = "ldr"
    val args = List(dst, src)
}

case class LoadPair(dst1: Reg, dst2: Reg, addr: MemOperand) extends Instruction {
    val mnemonic: String = "ldp"
    val args = List(dst1, dst2, addr)
}

case class StorePair(src1: Reg, src2: Reg, addr: MemOperand) extends Instruction {
    val mnemonic: String = "stp"
    val args = List(src1, src2, addr)
}

object Push {
    def apply(reg: Reg): StorePair = StorePair(reg, XZR, MemPre(SP, Imm16(16)))
    def apply(reg1: Reg, reg2: Reg): StorePair = StorePair(reg1, reg2, MemPre(SP, Imm16(16)))
}

object Pop {
    def apply(reg: Reg): LoadPair = LoadPair(reg, XZR, MemPost(SP, Imm16(16)))
    def apply(reg1: Reg, reg2: Reg): LoadPair = LoadPair(reg1, reg2, MemPost(SP, Imm16(16)))
}

/* ---------------------------- Branch Instructions ------------------------- */

// minuend - subbtrahend
case class Cmp(minuend: Reg, subtrahend: Operand) extends Instruction {
    val mnemonic: String = "cmp"
    val args = List(minuend, subtrahend)
}

enum Cond {
    case EQ, NE, GT, GE, LT, LE, VS

    def repr(): String = this.toString().toLowerCase()
}

case class Branch private (label: Branchable, condition: Option[Cond]) extends Instruction {
    val mnemonic = condition match {
        case Some(c) => s"b.${c.repr()}"
        case None    => "b"
    }
    val args = List(label)
}
object Branch {
    def apply(label: Branchable): Branch = Branch(label, None)
    def apply(label: Branchable, condition: Cond): Branch = 
        Branch(label, Some(condition))
}


/* ------------------------ Arithmetic Instructions ------------------------- */

case class Add(dst: Reg, op1: Reg, op2: Operand) extends Instruction {
    val mnemonic: String = "add"
    val args = List(dst, op1, op2)
}
object AddWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand): ListBuffer[Instruction] = {
        ListBuffer(
          Add(dst, op1, op2),
          Branch(???, Cond.VS) // TODO: Branch to overflow handler
        )
    }
}

case class Sub(dst: Reg, op1: Reg, op2: Operand) extends Instruction {
    val mnemonic: String = "sub"
    val args = List(dst, op1, op2)
}
object SubWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand): ListBuffer[Instruction] = {
        ListBuffer(
          Sub(dst, op1, op2),
          Branch(???, Cond.VS) // TODO: Branch to overflow handler
        )
    }
}

// Sign extended multiply
case class SMul(dst: Reg, op1: Reg, op2: Reg) extends Instruction {
    val mnemonic: String = "smul"
    val args = List(dst, op1, op2)
}
object MulWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Reg): ListBuffer[Instruction] = {
        ListBuffer(
            SMul(dst, op1, op2),
            Cmp(dst, ExtendedReg(dst, Extension.sxtw)) // TODO handle X and W reg
        )
    }
}

case class EOR(dst: Reg, op1: Reg, op2: Operand) extends Instruction {
    val mnemonic: String = "eor"
    val args = List(dst, op1, op2)
}


/* ------------------------- Memory Addressing Mode ------------------------- */

case class MemImm private (r: Reg, v: Option[Imm16]) extends MemOperand with Mem {
    def repr(): String =
        s"[${r.repr()}${v.map(s => s", ${s.repr()}").getOrElse("")}]"
}
object MemImm {
    def apply(r: Reg, v: Imm16): MemImm = MemImm(r, Some(v))
    def apply(r: Reg): MemImm = MemImm(r, None)
}

case class MemPre(r: Reg, v: Imm16) extends MemOperand {
    def repr(): String = s"[${r.repr()}, ${v.repr()}]!"
}

case class MemPost(r: Reg, v: Imm16) extends MemOperand {
    def repr(): String = s"[${r.repr()}], ${v.repr()}"
}


/* -------------------------------- Labels ---------------------------------- */

case class DefLabel(label: Label) extends Instruction {
    override val tabs: Int = 0
    val mnemonic: String = s"${label.repr()}:"
    val args = Nil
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
    val exit = GlobalLabel("exit")
}

case class PredefinedLabel private (name: String) extends FunLabel
object PredefinedLabel {
    def apply(name: String): PredefinedLabel = PredefinedLabel(s"_$name")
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

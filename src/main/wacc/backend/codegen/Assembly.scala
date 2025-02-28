package wacc.backend.codegen

import scala.collection.mutable.ListBuffer
import wacc.frontend.semantics.SemType
import wacc.frontend.semantics.ArrayST
import wacc.frontend.semantics.PairST
import wacc.frontend.semantics.IntST
import wacc.frontend.semantics.CharST
import wacc.frontend.semantics.BoolST
import wacc.frontend.semantics.StringST
import wacc.frontend.semantics.?
import wacc.backend.codegen.CodeGenerator.VarMemMap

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
    def repr(): String =
        s"\"${value
                .replace("\u0000", "\\0")
                .replace("\b", "\\b")
                .replace("\t", "\\t")
                .replace("\n", "\\n")
                .replace("\f", "\\f")
                .replace("\r", "\\r")
                .replace("\"", "\\\"")}\""
}

// Memory access modes pre-index, post-index and offset
sealed trait MemOperand extends Representable

// Register, immediates, extended registers, shifted immediates and lower 12 btis of the labels
sealed trait Operand extends Representable

// Either register or stack address i.e. [FP, #-16]

sealed trait RegOrMem extends Representable

sealed trait Reg extends RegOrMem with Operand {
    protected val id: Int
    def toX: XReg = XReg(id)
    def toW: WReg = WReg(id)
    val size: Int
}
case object Reg {
    val numOfRegs: Int = 32
}

case class Imm(imm: Int) extends Operand {
    def repr(): String = s"#$imm"
}
case object Imm {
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

case class AddressPage(dst: Reg, label: Label) extends Instruction("adrp")

case object Return extends Instruction("ret")

/* ----------------------------Move Instructions----------------------------- */

case class Move(dst: Reg, src: Operand) extends Instruction("mov")
case object Move {
    /* Move can only hold 16 bit immediates so shifts must be used for large values */
    def moveImmediate(imm: Int, dst: Reg): ListBuffer[Instruction] = {
        val lowerMask = 0x0000ffff

        if (imm.fitsInSigned(17)) {
            ListBuffer(Move(dst, Imm(imm)))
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
case object Load {
    def apply(dst: Reg, src: MemOperand, semType: SemType): Instruction =
        semType match {
            case StringST | ? | ArrayST(_) | PairST(_, _) => Load(dst.toX, src)
            case IntST                                    => Load(dst.toW, src)
            case CharST | BoolST                          => LoadByte(dst.toW, src)
            case _ => throw new MatchError("Unmatched case in store")
        }
}

case class LoadByte(dst: Reg, src: MemOperand) extends Instruction("ldrb")

case class LoadUnscaled(dst: Reg, src: MemOperand) extends Instruction("ldur")
case object LoadUnscaled {
    def apply(dst: Reg, src: MemOperand, semType: SemType): Instruction =
        semType match {
            case StringST | ? | ArrayST(_) | PairST(_, _) => LoadUnscaled(dst.toX, src)
            case IntST                                    => LoadUnscaled(dst.toW, src)
            case CharST | BoolST                          => LoadUnscaledByte(dst.toW, src)
            case _ => throw new MatchError("Unmatched case in store")
        }
}

case class LoadUnscaledByte(dst: Reg, src: MemOperand) extends Instruction("ldurb")

case class LoadPair(dst1: Reg, dst2: Reg, addr: MemOperand) extends Instruction("ldp")

case object LoadSafe {
    def apply(dst: Reg, src: Mem, semType: SemType): ListBuffer[Instruction] =
        (src: @unchecked) match {
            case Mem(reg, Some(Imm(imm))) =>
                if (imm.fitsInUnSigned(12))
                    ListBuffer(Load(dst, src, semType))
                else if (imm.fitsInSigned(9))
                    ListBuffer(LoadUnscaled(dst, src, semType))
                else
                    ListBuffer(Push(tempReg)) ++
                        Move.moveImmediate(imm, tempReg) ++
                        ListBuffer(
                          Load(dst, Mem(reg, tempReg), semType),
                          Pop(tempReg)
                        )
        }
}

case class Store(src: Reg, dst: MemOperand) extends Instruction("str")
case object Store {
    def apply(src: Reg, dst: MemOperand, semType: SemType): Instruction =
        semType match {
            case StringST | ? | ArrayST(_) | PairST(_, _) => Store(src.toX, dst)
            case IntST                                    => Store(src.toW, dst)
            case CharST | BoolST                          => StoreByte(src.toW, dst)
            case _ => throw new MatchError("Unmatched case in store")
        }
}

case class StoreByte(src: Reg, dst: MemOperand) extends Instruction("strb")

case class StoreUnscaled(dst: Reg, src: MemOperand) extends Instruction("stur")
case object StoreUnscaled {
    def apply(src: Reg, dst: MemOperand, semType: SemType): Instruction =
        semType match {
            case StringST | ? | ArrayST(_) | PairST(_, _) => StoreUnscaled(src.toX, dst)
            case IntST                                    => StoreUnscaled(src.toW, dst)
            case CharST | BoolST                          => StoreUnscaledByte(src.toW, dst)
            case _ => throw new MatchError("Unmatched case in store")
        }
}

case class StoreUnscaledByte(dst: Reg, src: MemOperand) extends Instruction("sturb")

case class StorePair(src1: Reg, src2: Reg, addr: MemOperand) extends Instruction("stp")

case object StoreSafe {
    def apply(src: Reg, dst: Mem, semType: SemType): ListBuffer[Instruction] =
        (dst: @unchecked) match {
            case Mem(reg, Some(Imm(imm))) =>
                if (imm.fitsInUnSigned(12))
                    ListBuffer(Store(src, dst, semType))
                else if (imm.fitsInSigned(9))
                    ListBuffer(StoreUnscaled(src, dst, semType))
                else
                    ListBuffer(Push(tempReg)) ++
                        Move.moveImmediate(imm, tempReg) ++
                        ListBuffer(
                          Store(src, Mem(reg, tempReg), semType),
                          Pop(tempReg)
                        )
        }
}

case object Push {
    def apply(reg: Reg): StorePair = StorePair(reg, XZR, MemPre(SP, Imm(-16)))
    def apply(reg1: Reg, reg2: Reg): StorePair = StorePair(reg1, reg2, MemPre(SP, Imm(-16)))
}

case object Pop {
    def apply(reg: Reg): LoadPair = LoadPair(reg, XZR, MemPost(SP, Imm(16)))
    def apply(reg1: Reg, reg2: Reg): LoadPair = LoadPair(reg1, reg2, MemPost(SP, Imm(16)))
}

/* ---------------------------- Branch Instructions ------------------------- */

// minuend - subbtrahend
case class Cmp(minuend: Reg, subtrahend: Operand) extends Instruction("cmp")

case class CmpBranchZero(reg: Reg, label: Label) extends Instruction("cbz")

case class Tst(reg: Reg, op1: Operand) extends Instruction("tst")

case class Cset(dst: Reg, cond: Cond) extends Instruction("cset")

case class CondSelect(dst: Reg, regTrue: Reg, regFalse: Reg, cond: Cond) extends Instruction("csel")

enum Cond extends Representable {
    case EQ, NE, GT, GE, LT, LE, VS

    def repr(): String = this.toString().toLowerCase()
}

case class Branch private (label: Branchable, condition: Option[Cond])
    extends Instruction(condition.map(c => s"b.${c.repr()}").getOrElse("b")) {
    override lazy val args = List(label)
}
case object Branch {
    def apply(label: Branchable): Branch = Branch(label, None)
    def apply(label: Branchable, condition: Cond): Branch =
        Branch(label, Some(condition))
}

case class Call(function: FunLabel) extends Instruction("bl")

case object CallWithSaveArgs {
    def apply(
        argsEvaluationInstrs: => ListBuffer[Instruction],
        callInstrs: => ListBuffer[Instruction]
    )(implicit functionCtx: FunctionCtx, varToMem: VarMemMap): ListBuffer[Instruction] = {
        CodeGenerator.saveCallerSavedArgs() ++ argsEvaluationInstrs ++ callInstrs ++ CodeGenerator
            .restoreCallerSavedArgs()
    }
}

/* ------------------------ Arithmetic Instructions ------------------------- */

case class Add(dst: Reg, op1: Reg, op2: Operand) extends Instruction("add")

case class AddSetFlag(dst: Reg, op1: Reg, op2: Operand) extends Instruction("adds")

case object AddWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          AddSetFlag(dst, op1, op2),
          Branch(OverflowError.label, Cond.VS)
        )
    }
}

case object AddImm {
    def apply(dst: Reg, op1: Reg, op2: Operand): ListBuffer[Instruction] = (op2: @unchecked) match {
        case Imm(imm) =>
            if (imm < 0)
                SubImm(dst, op1, Imm(-imm))
            else if (imm == 0)
                ListBuffer.empty
            else if (imm.fitsInUnSigned(12))
                ListBuffer(Add(dst, op1, op2))
            else
                ListBuffer(Push(tempReg)) ++
                    Move.moveImmediate(imm, tempReg) ++
                    ListBuffer(
                      Add(dst, op1, op2),
                      Pop(tempReg)
                    )
    }
}

case class Sub(dst: Reg, op1: Reg, op2: Operand) extends Instruction("sub")

case class SubSetFlag(dst: Reg, op1: Reg, op2: Operand) extends Instruction("subs")

case object SubWithOverFlow {
    def apply(dst: Reg, op1: Reg, op2: Operand)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          SubSetFlag(dst, op1, op2),
          Branch(OverflowError.label, Cond.VS)
        )
    }
}

case object SubImm {
    def apply(dst: Reg, op1: Reg, op2: Operand): ListBuffer[Instruction] = (op2: @unchecked) match {
        case Imm(imm) =>
            if (imm < 0)
                SubImm(dst, op1, Imm(-imm))
            else if (imm == 0)
                ListBuffer.empty
            else if (imm.fitsInUnSigned(12))
                ListBuffer(Sub(dst, op1, op2))
            else
                ListBuffer(Push(tempReg)) ++
                    Move.moveImmediate(imm, tempReg) ++
                    ListBuffer(
                      Sub(dst, op1, op2),
                      Pop(tempReg)
                    )
    }
}

// Sign extended multiply
case class SMull(dst: Reg, op1: Reg, op2: Reg) extends Instruction("smull")
case object MulWithOverFlow {
    def apply(dst: WReg, op1: WReg, op2: WReg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          SMull(dst.toX, op1, op2),
          Cmp(dst.toX, ExtendedReg(dst, Extension.sxtw)),
          Branch(OverflowError.label, Cond.NE)
        )
    }
}

case class SDiv(dst: Reg, op1: Reg, op2: Reg) extends Instruction("sdiv")
case object DivWithZeroErr {
    def apply(dst: WReg, op1: WReg, op2: WReg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(
          Cmp(op2, Imm(0)),
          Branch(ZeroDivisionError.label, Cond.EQ),
          SDiv(dst, op1, op2)
        )
    }
}

// dst = (op1 * op2) - op3
case class Msub(dst: Reg, op1: Reg, op2: Reg, op3: Reg) extends Instruction("msub")

case object ModWithZeroErr {
    // DOES NOT WORK IF OP1 = OP2
    def apply(dst: WReg, op1: WReg, op2: WReg)(using
        CodeGenerator.PredefinedFuns
    ): ListBuffer[Instruction] = {
        ListBuffer(Push(tempReg)) ++ DivWithZeroErr(tempReg.toW, op1, op2) ++ ListBuffer(
          Msub(dst, tempReg.toW, op2, op1),
          Pop(tempReg)
        )
    }
}

case class Neg(dst: Reg, src: Reg) extends Instruction("neg")

case class NegSetFlag(dst: Reg, src: Reg) extends Instruction("negs")

case object NegWithOverFlow {
    def apply(dst: WReg, src: WReg)(using CodeGenerator.PredefinedFuns): ListBuffer[Instruction] =
        ListBuffer(
          NegSetFlag(dst, src),
          Branch(OverflowError.label, Cond.VS)
        )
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
case object Mem {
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
case object BranchLabel {
    def apply()(implicit ctx: BranchCtx): BranchLabel = {
        val scopeStr = if ctx.scope == GlobalLabel.main then "" else ctx.scope.name
        val label = BranchLabel(s".L$scopeStr${ctx.counter}")
        ctx.counter += 1
        label
    }
}

case class LocalLabel private (name: String) extends FunLabel
case object LocalLabel {
    def apply(name: String): LocalLabel = new LocalLabel(s"wacc_$name")
}

case class StrLabel private (name: String) extends Label
case object StrLabel {
    def apply(literal: String)(implicit ctx: StringLabelCtx): StrLabel =
        ctx.getOrElseUpdate(literal, new StrLabel(s".L._${ctx.scope}_str${ctx.size}"))
}

case class GlobalLabel(name: String) extends FunLabel
case object GlobalLabel {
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
case object PredefinedLabel {
    def apply(name: String): PredefinedLabel = new PredefinedLabel(s"_$name")
}

sealed trait XReg extends Reg {
    val size = XReg.size
    def repr(): String = s"X$id"
}
case object XReg {
    val size = 8

    private val registers: Array[XReg] =
        (0 until Reg.numOfRegs - 1)
            .map(n =>
                new XReg {
                    protected val id: Int = n
                }
            )
            .toArray
    def apply(id: Int) = id match {
        case id if id == Reg.numOfRegs => XZR
        case _                         => registers(id)
    }
}

sealed trait WReg extends Reg {
    val size = WReg.size
    def repr(): String = s"W$id"
}
case object WReg {
    val size = 4

    private val registers: Array[WReg] =
        (0 until Reg.numOfRegs - 1)
            .map(n =>
                new WReg {
                    protected val id: Int = n
                }
            )
            .toArray
    def apply(id: Int) = id match {
        case id if id == Reg.numOfRegs => WZR
        case _                         => registers(id)
    }
}

case object XZR extends XReg {
    protected val id: Int = Reg.numOfRegs
    override def repr(): String = "XZR"
}

case object WZR extends WReg {
    protected val id: Int = Reg.numOfRegs
    override def repr(): String = "WZR"
}

val retReg = XReg(0)
val tempReg = XReg(8)
val calcReg1 = XReg(9)
val calcReg2 = XReg(10)
val ip0 = XReg(16)
val ip1 = XReg(17)
val pr = XReg(18)

case object FP extends XReg {
    protected val id: Int = 29
    override def repr(): String = "FP"
}

case object LR extends XReg {
    protected val id: Int = 30
    override def repr(): String = "LR"
}

case object SP extends XReg {
    protected val id: Int = Reg.numOfRegs - 1
    override def repr(): String = "SP"
}

val argRegs: Array[Reg] = (0 to 7).map(XReg(_)).toArray

val spAllign = 16
def roundUpToAllign(n: Int, allign: Int): Int =
    (n + (allign - 1)) & ~(allign - 1)

package wacc.backend.codegen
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

case class Global(label: Label) extends Instruction {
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

case object Return extends Instruction {
    def repr(): String = "ret"
}

case object Exit extends Instruction {
    def repr(): String = "bl exit"
}

case class Move(dst: Argument, src: Argument) extends Instruction {
    def repr(): String = s"mov ${dst.repr()} ${src.repr()}"
}

case class Store(dst: Reg, src: MemOperand) extends Instruction {
    def repr(): String = s"str ${dst.repr()} ${src.repr()}"
}

case class Load(dst: Reg, src: MemOperand) extends Instruction {
    def repr(): String = s"ldr ${dst.repr()} ${src.repr()}"
}

case class LoadPair(dst1: Reg, dst2: Reg, addr: MemOperand) extends Instruction {
    def repr(): String = s"ldp ${dst1.repr()}, ${dst2.repr()}, ${addr.repr()}"
}

case class StorePair(src1: Reg, src2: Reg, addr: MemOperand) extends Instruction {
    def repr(): String = s"stp ${src1.repr()}, ${src2.repr()}, ${addr.repr()}"
}

case class Call(label: Label) extends Instruction {
    def repr(): String = s"bl ${label.repr()}"
}

enum Cond {
    case EQ, NE, GT, GE, LT, LE

    def repr(): String = this.toString().toLowerCase()
}

case class Branch(label: Label, condition: Option[Cond] = None) extends Instruction {
    def repr(): String = condition match {
        case Some(c) => s"b.${c.repr()} ${label.repr()}"
        case None    => s"b ${label.repr()}"
    }
}

case class Add(src: Reg, dest: Option[Reg], immediate: Argument) extends Instruction {
    def repr(): String = ""
}

case class CreateLabel(label: Label) extends Instruction {
    override val tabs: Int = 0
    def repr(): String = s"${label.repr()}:"
}

// Arguments
case class Imm(v: Int) extends Argument {
    def repr(): String = s"#$v"
}

case class MemImm(r: Reg, v: Imm) extends MemOperand {
    def repr(): String = s"[${r.repr()}, ${v.repr()}]"
}

case class MemPre(r: Reg, v: Imm) extends MemOperand {
    def repr(): String = s"[${r.repr()}, ${v.repr()}]!"
}

case class MemPost(r: Reg, v: Imm) extends MemOperand {
    def repr(): String = s"[${r.repr()}], ${v.repr()}"
}

case class Label(name: String, local: Boolean = false) extends Argument {
    def repr(): String = if local then s".L.$name" else name
}

sealed trait Mem extends Argument

// from lecture vid
sealed trait Reg extends Mem {
    def repr(): String = this.toString().toLowerCase()
}

// represents a memory location in the stack
// Needs to be loaded into a register to use
trait StackMem extends Mem {
    val stackOffset: Int 

    def calcLocation: String = {
        val offset = 64 * stackOffset
        s"[${FP.repr()}, #-${offset}]"
    }

    def repr(): String = calcLocation
}

case class stackMem(_stackOffset: Int) extends StackMem {
    override val stackOffset = _stackOffset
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

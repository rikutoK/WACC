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
sealed trait Formattable {
    def format(): String
}

sealed trait Argument extends Formattable
sealed trait MemOperand extends Argument

sealed trait Calculation extends Argument
case class Immediate(v: Int) extends Argument {
    def format(): String = s"#$v"
}

sealed trait Instruction extends Formattable

case object Return extends Instruction {
    def format(): String = "ret"
}
case object Skip extends Instruction {
    def format(): String = ""
}

case object Exit extends Instruction {
    def format(): String = " bl exit"
}

case class Move(dst: Argument, src: Argument) extends Instruction {
    def format(): String = s"mov ${dst.format()} ${src.format()}"
}

case class Store(dst: Reg, src: MemOperand) extends Instruction {
    def format(): String = s"str ${dst.format()} ${src.format()}"
}

case class Load(dst: Reg, src: MemOperand) extends Instruction {
    def format(): String = s"ldr ${dst.format()} ${src.format()}"
}

case class Call(label: Label) extends Instruction {
    def format(): String = s"bl ${label.format()}"
}

enum Cond {
    case EQ, NE, GT, GE, LT, LE
}

case class Branch(condition: Cond, label: Label) extends Instruction {
    def format(): String = ???
}

case class Add(src: Reg, dest: Option[Reg], immediate: Argument) extends Instruction {
    def format(): String = ""
}

case class Label(name: String) extends Instruction {
    def format(): String = s"$name"
}

case class Imm(v: Int) extends Argument {
    def format(): String = s"#${v}"
}

case class MemImm(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r.format()}, ${v.format()}]"
}

case class MemPre(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r.format()}, ${v.format()}]!"
}

case class MemPost(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r.format()}], ${v.format()}"
}

// from lecture vid
sealed trait Reg extends Argument {
    def format(): String = this match
        case FP  => "FP"
        case X0  => "X0"
        case X1  => "X1"
        case X2  => "X2"
        case X3  => "X3"
        case X4  => "X4"
        case X5  => "X5"
        case X6  => "X6"
        case X7  => "X7"
        case X8  => "X8"
        case X9  => "X9"
        case X10 => "X10"
        case X11 => "X11"
        case X12 => "X12"
        case X13 => "X13"
        case X14 => "X14"
        case X15 => "X15"
        case X16 => "X16"
        case X17 => "X17"
        case X18 => "X18"
        case X19 => "X19"
        case X20 => "X20"
        case X21 => "X21"
        case X22 => "X22"
        case X23 => "X23"
        case X24 => "X24"
        case X25 => "X25"
        case X26 => "X26"
        case X27 => "X27"
        case X28 => "X28"
        case LR  => "LR"
        case SP  => "SP"
        case XZR => "XZR"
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

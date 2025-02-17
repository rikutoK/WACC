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

case class Exit(arg: Argument) extends Instruction {
    def format(): String = s"    mov w0, ${arg.format()}\n    bl exit"
}

case class Add(src: Reg, dest: Option[Reg], immediate: Argument) extends Instruction {
    def format(): String = ""
}

case class Label(name: String) extends Instruction {
    def format(): String = ""
}

case class Imm(v: Int) extends Argument {
    def format(): String = s"#${v}"
}

case class MemImm(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r}, ${v}]"
}

case class MemPre(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r}, ${v}]!"
}

case class MemPost(r: Reg, v: Imm) extends MemOperand {
    def format(): String = s"[${r}], ${v}"
}

// from lecture vid
enum Reg extends Argument {
    // argument - caller
    case X0 extends Reg
    case X1 extends Reg
    case X2 extends Reg
    case X3 extends Reg
    case X4 extends Reg
    case X5 extends Reg
    case X6 extends Reg
    case X7 extends Reg

    // indirect result - caller
    case X8 extends Reg // xr

    // general purpose - caller
    case X9 extends Reg
    case X10 extends Reg
    case X11 extends Reg
    case X12 extends Reg
    case X13 extends Reg
    case X14 extends Reg
    case X15 extends Reg

    // "inter-procedural scratch" - special
    case X16 extends Reg // ip0
    case X17 extends Reg // ip1

    // platform register - special
    case X18 extends Reg // pr

    // general purpose - callee
    case X19 extends Reg
    case X20 extends Reg
    case X21 extends Reg
    case X22 extends Reg
    case X23 extends Reg
    case X24 extends Reg
    case X25 extends Reg
    case X26 extends Reg
    case X27 extends Reg
    case X28 extends Reg

    // frame/base pointer - special
    case FP extends Reg

    // link register - special
    case LR extends Reg

    // stack pointer - special
    case SP extends Reg

    // zero register
    case XZR extends Reg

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

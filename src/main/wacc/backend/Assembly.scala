package wacc.backend
/*

 * enum class for registers
 * some argument class
    - register
    - immediate value
    - calculation ([sp - #16]!)
 * label class containing list of instr
 * instr class with corresponding arguments

 */

sealed trait Argument {
    val register: Option[Reg]
    val immediate: Option[Int]
    val indirect: Option[Int]
    val memAccess: Option[Reg]
}

sealed trait Calculation extends Argument

sealed trait Instruction

case object Return extends Instruction
case class Exit() extends Instruction

case class Add(src: Reg, dest: Option[Reg], immediate: Argument) extends Instruction

case class Label(name: String) extends Instruction

// from lecture vid
enum Reg extends Argument:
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

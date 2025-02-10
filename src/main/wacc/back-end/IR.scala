package wacc
// IDEAS FOR AARCH64 IR

/* 
    this is not a general IR needs to be chnaged if we
    want to support other architectures for extension
 */ 


/* 

 * enum class for registers
 * some argument class
    - register
    - immediate value
    - calculation ([sp - #16]!)
 * label class containing list of instr
 * instr class with corresponding arguments

 */

 // from lecture vid
enum Reg:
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
    case X8 extends Reg //xr

    // general purpose - caller
    case X9 extends Reg
    case X10 extends Reg
    case X11 extends Reg
    case X12 extends Reg
    case X13 extends Reg
    case X14 extends Reg
    case X15 extends Reg

    // "inter-procedural scratch" - special
    case X16 extends Reg //ip0
    case X17 extends Reg //ip1

    // platform register - special
    case X18 extends Reg //pr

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
    case X29 extends Reg //fp

    // link register - special
    case X30 extends Reg //lr

    // stack pointer - special
    case X31 extends Reg //sp



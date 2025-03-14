package wacc.backend.codegen

import wacc.backend.{codegen}
import scala.Option

object PeepHole {
    def optimize(instrs: List[Instruction]): List[Instruction] = instrs match {
        case Nil => Nil
        case Move(d1, s1) :: Move(d2, s2) :: is if d1 == s2 && d2 == s1 =>
            Move(d1, s1) :: optimize(is)
        case Move(d1, s1) :: Move(d2, s2) :: is if d1 == d2 && s1 == s2 =>
            Move(d1, s1) :: optimize(is)
        case i :: is =>
            replaceInstr(i) match {
                case Some(x) => x :: optimize(is)
                case None    => optimize(is)
            }

    }

    def replaceInstr(instr: Instruction): Option[Instruction] = instr.match {
        case Add(r1, r2, Imm(0)) => maybeRedundantOp(r1, r2)
        case Add(r1, r2, XZR)    => maybeRedundantOp(r1, r2)
        case Add(r1, r2, WZR)    => maybeRedundantOp(r1, r2)
        case Sub(r1, r2, Imm(0)) => maybeRedundantOp(r1, r2)
        case Sub(r1, r2, XZR)    => maybeRedundantOp(r1, r2)
        case Sub(r1, r2, WZR)    => maybeRedundantOp(r1, r2)
        case And(r1, _, Imm(0))  => Some(Move(r1, Imm(0)))
        case And(r1, _, XZR)     => Some(Move(r1, Imm(0)))
        case And(r1, _, WZR)     => Some(Move(r1, Imm(0)))
        case And(r1, XZR, _)     => Some(Move(r1, Imm(0)))
        case And(r1, WZR, _)     => Some(Move(r1, Imm(0)))
        case Move(r1, r2: Reg)   => maybeRedundantOp(r1, r2)
        case x                   => Some(x)
    }

    def maybeRedundantOp(r1: Reg, r2: Reg): Option[Instruction] =
        if (r1 == r2) {
            None
        } else {
            Some(Move(r1, r2))
        }
}

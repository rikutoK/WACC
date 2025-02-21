package wacc.backend.codegen

import scala.collection.{mutable}
import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}
import wacc.backend.codegen.Instruction

class RegisterCtx() {
    var callerSavedArgs = List[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    var callerSavedGeneral = List[Reg](X9, X10, X11, X12, X13, X14, X15)
    var calleeSaved = List[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)
}

object RegisterCtx {
    val allCallerSavedArgs = Set[Reg](X0, X1, X2, X3, X4, X5, X6, X7)
    val allCallerSavedGeneral = Set[Reg](X9, X10, X11, X12, X13, X14, X15)
    val allCalleeSaved = Set[Reg](X19, X20, X21, X22, X23, X24, X25, X26, X27, X28)
}

sealed trait PredefinedFun {
    val label: Label
    val instructions: List[Instruction]
}

case object ReadInt extends PredefinedFun {
    val label = Label("_readi")
    val specifierLabel = Label("_read_str0", local = true)
    val specifierValue = "%d"
    val instructions = List(
      Word(2),
      CreateLabel(specifierLabel),
      StringData(specifierValue),
      Align(4),
      CreateLabel(label),
      StorePair(X0, LR, MemPre(SP, Imm(-16))),
      Move(X1, SP),
      Address(X0, specifierLabel),
      Call(Label("scanf")),
      LoadPair(X0, LR, MemPost(SP, Imm(16))),
      codegen.Return
    )
}

object CodeGenerator {
    type VarMemMap = mutable.Map[String, Mem]
    type StringMap = mutable.Map[Label, String]
    type PredefinedFuns = mutable.Set[PredefinedFun]

    var curStackOffset: Int = 0

    def generateAssembly(ast: Program): List[Instruction] = {
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val stringMap: StringMap = mutable.Map()
        implicit val predefinedFuns: PredefinedFuns = mutable.Set()

        lazy val stringData = stringMap.flatMap(generateStringData(_))
        val prologue = List(
          Align(4),
          Text,
          Global(Label("main")),
          CreateLabel(Label("main")),
          StorePair(FP, LR, MemPre(SP, Imm(-16))),
          Move(FP, SP)
        )
        val mainAsm = ast.main.toList.flatMap(generateFromStmt(_, RegisterCtx()))
        val funAsm = ast.fs.flatMap(generateFromFun(_, RegisterCtx()))
        lazy val predefinedAsm = predefinedFuns.map(_.instructions).flatten
        List(Data) ++ stringData ++ prologue ++ mainAsm ++ funAsm ++ predefinedAsm
    }

    private def generateStringData(entry: (Label, String)): ListBuffer[Instruction] = {
        val (label, s) = entry
        ListBuffer(Word(s.length()), CreateLabel(label), StringData(s))
    }

    private def generateFromFun(fun: Fun, regCtx: RegisterCtx)(implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = {
        val Fun(_, Id(name, _), params, body) = fun

        // First set up the regCtx
        params.foreach { case Parameter(_, Id(id, _)) =>
            regCtx.callerSavedArgs match {
                case r :: rs =>
                    varToMem(id) = r
                    regCtx.callerSavedArgs = rs
                case Nil => ???
            }
        }

        body.foldLeft(ListBuffer[Instruction](CreateLabel(Label(name))))(
          _ ++= generateFromStmt(_, regCtx)
        )
    }

    private def getNextReg(regCtx: RegisterCtx)(implicit varToMem: VarMemMap): (Reg, ListBuffer[Instruction]) = {
        regCtx.callerSavedGeneral match {
            case r :: rs =>
                regCtx.callerSavedArgs = rs
                (r, ListBuffer())
            case Nil => regCtx.calleeSaved match {
                case r :: rs =>
                    regCtx.calleeSaved = rs
                    (r, ListBuffer())
                case Nil => freeRegs(regCtx)
            }
        }
    }

    // Push all the registers in use (aside from arguments) to the stack
    private def freeRegs(regCtx: RegisterCtx)(implicit varToMem: VarMemMap): (Reg, ListBuffer[Instruction]) = {

        var instr: ListBuffer[Instruction] = ListBuffer()
        var tempMem: stackMem = stackMem(curStackOffset)
        var variableName: String = ""

        for (r <- regCtx.callerSavedGeneral) {
            instr += Store(r, MemPre(SP, Imm(-16)))
            tempMem =  stackMem(curStackOffset)
            variableName = varToMem.collect{ case (k, v) if v == r => k }.head
            varToMem.update(variableName, tempMem.copy())
            curStackOffset += 16
            regCtx.callerSavedGeneral = regCtx.callerSavedGeneral :+ r
        }

        for (r <- regCtx.calleeSaved) {
            instr += Store(r, MemPre(SP, Imm(-16)))
            tempMem =  stackMem(curStackOffset)
            variableName = varToMem.collect{ case (k, v) if v == r => k }.head
            varToMem.update(variableName, tempMem.copy())
            curStackOffset += 16
            regCtx.calleeSaved = regCtx.calleeSaved :+ r
        }
        
        return (getNextReg(regCtx)._1, instr)
    }

    private def generateFromStmt(stmt: semantics.Stmt, regCtx: RegisterCtx)(implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = stmt match {
        case stmt: semantics.Skip                         => ListBuffer()
        case semantics.VarDeclaration(_type, name, value) => ListBuffer()
        case semantics.Assign(target, value)              => ListBuffer()
        case semantics.Read(target) =>
            val (retReg, instr) = getNextReg(regCtx)
            target.semType match {
                case IntST =>
                    predefinedFuns += ReadInt
                    instr ++ generateFromLValue(target, retReg, regCtx) ++ ListBuffer(Call(ReadInt.label))
                case CharST => ???
                case _      => ???
            }
        case semantics.Free(expr) => ListBuffer()
        case semantics.Return(expr) =>
            val (target, instr) = getNextReg(regCtx)
            instr ++ generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Return)
        case semantics.Exit(expr) =>
            val (target, instr) = getNextReg(regCtx)
            instr ++ generateFromExpr(expr, target, regCtx) ++ ListBuffer(Move(X0, target), codegen.Exit)
        case semantics.Print(ln, expr)        => ListBuffer()
        case semantics.If(cond, thenB, elseB) => ListBuffer()
        case semantics.While(cond, body)      => ListBuffer()
        case semantics.Block(statments)       => ListBuffer()
    }

    private def generateFromExpr(expr: semantics.Expr, retReg: Reg, regCtx: RegisterCtx)(implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = expr match {
        case semantics.IntL(v)                         => ListBuffer()
        case semantics.BoolL(v)                        => ListBuffer()
        case semantics.CharL(v)                        => ListBuffer()
        case semantics.StringL(v)                      => ListBuffer()
        case semantics.NullPair(t)                     => ListBuffer()
        case semantics.Id(v, _type)                    => ListBuffer()
        case semantics.ArrayElem(ref, indecies, _type) => ListBuffer()
    }

    private def generateFromLValue(lvalue: semantics.LValue, retReg: Reg, regCtx: RegisterCtx)(
        implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = lvalue match {
        case semantics.ArrayElem(ref, indecies, _type) => ListBuffer()
        case semantics.FstPairElem(arg, _type)         => ListBuffer()
        case semantics.Id(arg, _type)                  => ListBuffer()
        case semantics.SndPairElem(arg, _type)         => ListBuffer()
    }

    private def generateFromRValue(rvalue: semantics.RValue, retReg: Reg, regCtx: RegisterCtx)(
        implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = rvalue match {
        case x: Expr                                 => generateFromExpr(x, retReg, regCtx)
        case semantics.FunCall(name, args, _)        => ListBuffer()
        case semantics.FstPairElem(arg, _type)       => ListBuffer()
        case semantics.SndPairElem(arg, _type)       => ListBuffer()
        case semantics.ArrayL(v, _type)              => ListBuffer()
        case semantics.PairL(firstV, secondV, _type) => ListBuffer()
    }

    private def generateFromBinOpApp(binOp: semantics.BinOpApp, retReg: Reg, regCtx: RegisterCtx)(
        implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = binOp match {
        case semantics.Mul(arg1, arg2, _type) => ListBuffer()
        case semantics.Div(arg1, arg2, _type) => ListBuffer()
        case semantics.Mod(arg1, arg2, _type) => ListBuffer()
        case semantics.Add(arg1, arg2, _type) => ListBuffer()
        case semantics.Sub(arg1, arg2, _type) => ListBuffer()
        case semantics.Gt(arg1, arg2, _type)  => ListBuffer()
        case semantics.Geq(arg1, arg2, _type) => ListBuffer()
        case semantics.Lt(arg1, arg2, _type)  => ListBuffer()
        case semantics.Leq(arg1, arg2, _type) => ListBuffer()
        case semantics.Eq(arg1, arg2, _type)  => ListBuffer()
        case semantics.Neq(arg1, arg2, _type) => ListBuffer()
        case semantics.And(arg1, arg2, _type) => ListBuffer()
        case semantics.Or(arg1, arg2, _type)  => ListBuffer()
    }

    private def generateFromUnOpApp(unOp: semantics.UnOpApp, retReg: Reg, regCtx: RegisterCtx)(
        implicit
        varToMem: VarMemMap,
        stringMap: StringMap,
        predefinedFuns: PredefinedFuns
    ): ListBuffer[Instruction] = unOp match {
        case semantics.Not(arg, _type) => ListBuffer()
        case semantics.Neg(arg, _type) => ListBuffer()
        case semantics.Len(arg, _type) => ListBuffer()
        case semantics.Ord(arg, _type) => ListBuffer()
        case semantics.Chr(arg, _type) => ListBuffer()
    }
}

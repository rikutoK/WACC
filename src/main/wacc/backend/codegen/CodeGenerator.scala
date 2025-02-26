package wacc.backend.codegen

import scala.collection.{mutable}
import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}
import scala.annotation.tailrec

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

class StringLabelCtx(val scope: String = "") extends mutable.Map[String, StrLabel] {
    private val map: mutable.Map[String, StrLabel] = mutable.Map()

    override def addOne(elem: (String, StrLabel)): this.type = {
        map.addOne(elem)
        this
    }
    override def iterator: Iterator[(String, StrLabel)] = map.iterator
    override def get(key: String): Option[StrLabel] = map.get(key)
    override def subtractOne(elem: String): this.type = {
        map.subtractOne(elem)
        this
    }

    def generateLiterals(): ListBuffer[Instruction] = {
        ListBuffer(Data) ++
            this.flatMap { case (str, label) =>
                ListBuffer(Word(str.size), DefLabel(label))
            } ++
            ListBuffer(Align(4))
    }
}

class BranchCtx(var counter: Int = 0)

object CodeGenerator {
    type VarMemMap = mutable.Map[String, Mem]
    type PredefinedFuns = mutable.Set[PredefinedFun]

    def generateAssembly(ast: Program): List[Instruction] = {
        implicit val strLabelCtx: StringLabelCtx = StringLabelCtx()
        implicit val predefinedFuns: PredefinedFuns = mutable.Set()
        implicit val branchCtx: BranchCtx = BranchCtx()

        // Generate functions
        val funAsm = ast.fs.flatMap(generateFromFun)

        // Generate main
        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        val offset: Int = mapVarToMem(ast.main)

        val prologue = List(
          Align(4),
          Text,
          Global(GlobalLabel.main),
          DefLabel(GlobalLabel.main),
          Push(FP, SP),
          Move(FP, SP),
          codegen.Sub(SP, SP, Imm16(offset)) // Allocate stack space for local variables
        )
        val mainAsm = generateFromStmts(ast.main)

        // Assemble everything together
        val predefinedAsm = predefinedFuns.map(_.instructions).flatten
        List(Data) ++ strLabelCtx
            .generateLiterals() ++ prologue ++ mainAsm ++ funAsm ++ predefinedAsm
    }

    extension (semType: SemType) {
        private def size: Int = (semType: @unchecked) match {
            case BoolST | CharST                      => 1
            case IntST                                => 4
            case StringST | ArrayST(_) | PairST(_, _) => 8 // Pointer type
        }
    }

    /* Traverses through a list of statements to asign memory space to variables
       updated in varMemMap. Returns the 16 bytes aligned offset for the SP to
       decrement by */
    private def mapVarToMem(stmts: Stmts)(implicit varToMem: VarMemMap): Int = {
        def memMapStmt(offset: Int, stmt: Stmt): Int = stmt match {
            case VarDeclaration(varType, Id(name, _), _) => {
                val newOffset: Int = offset + varType.size
                varToMem(name) = MemOffset(FP, Imm16(-newOffset))
                newOffset
            }
            case wacc.frontend.semantics.If(_, thenB, elseB) => {
                val _offset = memMapStmts(offset, thenB)
                memMapStmts(_offset, elseB)
            }
            case wacc.frontend.semantics.While(_, body) => memMapStmts(offset, body)
            case wacc.frontend.semantics.Block(body)    => memMapStmts(offset, body)
            case _                                      => offset
        }

        def memMapStmts(offset: Int, stmts: Stmts): Int =
            stmts.foldLeft(offset)(memMapStmt)

        val offset = memMapStmts(0, stmts)
        (offset + (16 - 1)) & ~(16 - 1) // Round up to the nearest 16
    }

    private def generateFromFun(fun: Fun)(implicit
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        val Fun(_, Id(name, _), params, body) = fun

        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        val offset = mapVarToMem(body)

        // First set up the regCtx
        params.foreach { case Parameter(_, Id(id, _)) =>
            regCtx.callerSavedArgs match {
                case r :: rs =>
                    varToMem(id) = r
                    regCtx.callerSavedArgs = rs
                case Nil => ???
            }
        }

        // TODO magic numbers
        ListBuffer(
          Push(FP, LR),
          Move(FP, SP),
          codegen.Sub(SP, SP, Imm16(offset)),
          DefLabel(LocalLabel(name))
        ) ++ generateFromStmts(body)
    }

    private def generateFromStmts(stmts: semantics.Stmts)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = stmts.foldLeft(ListBuffer())(_ ++ generateFromStmt(_))

    private def varStoredInReg(ref: LValue)(implicit varToMem: VarMemMap): Option[Reg] =
        ref match {
            case Id(id, _) =>
                varToMem(id) match {
                    case r: Reg => Some(r)
                    case _      => None
                }
            case _ => None
        }

    private def generateFromStmt(stmt: semantics.Stmt)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = stmt match {
        case stmt: semantics.Skip                     => ListBuffer.empty
        case semantics.VarDeclaration(_, name, value) => assignStmtGenerate(name, value)
        case semantics.Assign(target, value)          => assignStmtGenerate(target, value)
        case semantics.Read(target)                   => readGenerate(target)
        case semantics.Free(expr) =>
            generateStmtFromSingleExpr(expr, ListBuffer(Branch(GlobalLabel.free)))
        case semantics.Return(expr) =>
            generateStmtFromSingleExpr(
              expr,
              ListBuffer(Move(SP, FP), LoadPair(FP, LR, MemOffset(SP)), codegen.Return)
            )
        case semantics.Exit(expr) =>
            generateStmtFromSingleExpr(expr, ListBuffer(Branch(GlobalLabel.exit)))
        case semantics.Print(ln, expr) => {
            val fun: PredefinedFun = ((ln, expr.semType): @unchecked) match {
                case (true, IntST)     => PrintlnInt
                case (false, IntST)    => PrintInt
                case (true, StringST)  => PrintlnString
                case (false, StringST) => PrintString
            }
            generateStmtFromSingleExpr(expr, ListBuffer(Branch(fun.label)))
        }
        case semantics.If(cond, thenB, elseB) => ifStmtGenerate(cond, thenB, elseB)
        case semantics.While(cond, body)      => whileStmtGenerate(cond, body)
        case semantics.Block(statements)      => generateFromStmts(statements)
    }

    // TODO!!
    private def readGenerate(target: LValue)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        ???
    }

    private def assignStmtGenerate(target: LValue, value: RValue)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {

        def storeToMemory(target: LValue): ListBuffer[Instruction] = {
            ListBuffer(Push(X9)) ++
                generateFromLValue(target, X9) ++
                ListBuffer(Move(X10, X9), Pop(X9), Store(X9, MemOffset(X10)))
        }

        val finalInstr = target match {
            case Id(v, _) =>
                varToMem(v) match {
                    case x: Reg => ListBuffer(Move(x, X9))
                    case _      => storeToMemory(target)
                }
            case _ => storeToMemory(target)
        }

        generateFromRValue(value, X9) ++ finalInstr
    }

    private def ifStmtGenerate(cond: Expr, thenB: Stmts, elseB: Stmts)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        val elseBranch = BranchLabel()
        val contBranch = BranchLabel()

        return generateFromExpr(cond, X9) ++ ListBuffer(Cmp(XZR, X9), Branch(elseBranch, Cond.EQ))
            ++ generateFromStmts(thenB) ++ ListBuffer(Branch(contBranch), DefLabel(elseBranch))
            ++ generateFromStmts(elseB) ++ ListBuffer(DefLabel(contBranch))
    }

    private def whileStmtGenerate(cond: Expr, body: Stmts)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        val whileBranch = BranchLabel()
        val condBranch = BranchLabel()

        ListBuffer(Branch(condBranch), DefLabel(whileBranch)) ++ generateFromStmts(body)
            ++ ListBuffer(DefLabel(condBranch)) ++ generateFromExpr(cond, X9)
            ++ ListBuffer(Cmp(XZR, X9), Branch(whileBranch, Cond.NE))
    }

    private def generateStmtFromSingleExpr(
        expr: Expr,
        stmtInstrs: ListBuffer[Instruction]
    )(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        generateFromExpr(expr, X9) ++ ListBuffer(Move(X0, X9)) ++ stmtInstrs
    }

    private def generateFromExpr(expr: semantics.Expr, retReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = expr match {
        case semantics.IntL(i)  => Move.moveImmediate(i, retReg)
        case semantics.BoolL(b) => ListBuffer(Move(retReg, Imm16(b)))
        case semantics.CharL(c) => ListBuffer(Move(retReg, Imm16(c)))
        case semantics.StringL(v) => {
            val label = StrLabel(v)
            // Get the page bytes of the label and add the offset of the address
            ListBuffer(
              AdressPage(retReg, label),
              codegen.Add(retReg, retReg, Lower12Bits(label))
            )
        }
        case semantics.NullPair(t)                     => ListBuffer()
        case semantics.Id(v, _type)                    => ListBuffer()
        case semantics.ArrayElem(ref, indecies, _type) => ListBuffer()
        case expr: semantics.UnOpApp                   => generateFromUnOpApp(expr, retReg)
        case expr: semantics.BinOpApp                  => generateFromBinOpApp(expr, retReg)
    }

    private def generateFromLValue(lvalue: semantics.LValue, retReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def arrayElemGenerate(arrayElem: ArrayElem): ListBuffer[Instruction] = {
            // Handle the case where base pointer is stored in register
            val arrBaseInstr = varToMem(arrayElem.ref.v) match {
                case reg: Reg       => Move(X9, reg)
                case mem: MemOffset => Load(X9, mem)
            }

            // Pre: Array base pointer stored in X9 already
            @tailrec
            def arrayElemGenerateHelper(
                acc: ListBuffer[Instruction],
                arrayElem: ArrayElem
            ): ListBuffer[Instruction] =
                (arrayElem: @unchecked) match {
                    case ArrayElem(_, Nil, elemType) => acc ++ ListBuffer(Move(retReg, X9))
                    case a @ ArrayElem(id, expr :: es, ArrayST(elemType)) => {
                        val unfoldInstrs = generateFromExpr(expr, X10) ++
                            ListBuffer(
                              Pop(X9),
                              Cmp(X10, Imm16(0)),
                              // If index < 0 bounds move index to X1 for function call
                              CondSelect(X1, X10, X1, Cond.LT),
                              Branch(???, Cond.LT), // TODO indexOutOfBoundsLabel
                              Load(W11, MemOffset(X9)), // Load array size to W11
                              Cmp(X10, X11),
                              // If index >= size move index to X1 for function call
                              CondSelect(X1, X10, X1, Cond.GT),
                              Branch(???, Cond.GT), // TODO indexOutOfBoundsLabel
                              // Move 4 bytes to account for size
                              codegen.Add(X9, X9, Imm16(IntST.size)),
                              // X9 = X9 + X10 * size of type
                              codegen.Add(
                                X9,
                                X9,
                                ShiftedReg(
                                  X10,
                                  Shift.LSL,
                                  Imm16(Integer.numberOfTrailingZeros(elemType.size))
                                )
                              )
                            )

                        arrayElemGenerateHelper(
                          acc ++ unfoldInstrs,
                          ArrayElem(id, es, elemType)(a.pos)
                        )
                    }
                }

            arrayElemGenerateHelper(ListBuffer(arrBaseInstr), arrayElem)
        }

        def pairElemGenerate(arg: LValue, isFst: Boolean, retReg: Reg): ListBuffer[Instruction] = {
            val offset = if (isFst) 0 else 8 // TODO magic numbers

            def pairInstrs(reg: Reg): ListBuffer[Instruction] =
                ListBuffer(Load(retReg, MemOffset(reg, Imm16(offset))))

            varStoredInReg(arg) match {
                case Some(reg) => pairInstrs(reg)
                case None      => generateFromLValue(arg, retReg) ++ pairInstrs(retReg)
            }
        }

        (lvalue: @unchecked) match {
            case arrayElem: semantics.ArrayElem => arrayElemGenerate(arrayElem)
            case semantics.FstPairElem(arg, _)  => pairElemGenerate(arg, true, retReg)
            case semantics.SndPairElem(arg, _)  => pairElemGenerate(arg, false, retReg)
        }
    }

    private def generateFromRValue(rvalue: semantics.RValue, retReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = rvalue match {
        case x: Expr                                 => generateFromExpr(x, retReg)
        case semantics.FunCall(name, args, _)        => ListBuffer()
        case semantics.FstPairElem(arg, _type)       => ListBuffer()
        case semantics.SndPairElem(arg, _type)       => ListBuffer()
        case semantics.ArrayL(v, _type)              => ListBuffer()
        case semantics.PairL(firstV, secondV, _type) => ListBuffer()
    }

    private def generateFromBinOpApp(binOp: semantics.BinOpApp, retReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def generate(binOpInstrs: ListBuffer[Instruction]): ListBuffer[Instruction] = {
            generateFromExpr(binOp.arg1, X9) ++
                ListBuffer(Push(X9)) ++
                generateFromExpr(binOp.arg2, X9) ++
                ListBuffer(Move(X10, X9), Pop(X9)) ++
                binOpInstrs
        }

        def cmpFlagsToRegVal(cond: Cond): ListBuffer[Instruction] = {
            val passCmpBranch = BranchLabel()
            val contBranch = BranchLabel()
            ListBuffer(
              Cmp(X9, X10),
              Branch(passCmpBranch, cond),
              Move(X9, Imm16(false)),
              Branch(contBranch),
              DefLabel(passCmpBranch),
              Move(X9, Imm16(true)),
              DefLabel(contBranch)
            )
        }

        // X9 := arg1, X10 := arg2, res := X9
        val binOpInstrs = binOp match {

            case semantics.Mul(arg1, arg2, _) => MulWithOverFlow(X9, X9, X10)
            case semantics.Div(arg1, arg2, _) => DivWithZeroErr(X9, X9, X10)
            case semantics.Mod(arg1, arg2, _) => ModWithZeroErr(X9, X9, X10)
            case semantics.Add(arg1, arg2, _) => AddWithOverFlow(X9, X9, X10)
            case semantics.Sub(arg1, arg2, _) => SubWithOverFlow(X9, X9, X10)

            case semantics.Gt(arg1, arg2, _)  => cmpFlagsToRegVal(Cond.GT)
            case semantics.Geq(arg1, arg2, _) => cmpFlagsToRegVal(Cond.GE)
            case semantics.Lt(arg1, arg2, _)  => cmpFlagsToRegVal(Cond.LT)
            case semantics.Leq(arg1, arg2, _) => cmpFlagsToRegVal(Cond.LE)
            case semantics.Eq(arg1, arg2, _)  => cmpFlagsToRegVal(Cond.EQ)
            case semantics.Neq(arg1, arg2, _) => cmpFlagsToRegVal(Cond.NE)
            case semantics.And(arg1, arg2, _) => ListBuffer(codegen.And(X9, X9, X10))
            case semantics.Or(arg1, arg2, _)  => ListBuffer(codegen.Orr(X9, X9, X10))
        }

        generate(binOpInstrs)
    }

    private def generateFromUnOpApp(unOp: semantics.UnOpApp, retReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        val argInstrs = generateFromExpr(unOp.arg, retReg)

        val unOpInstrs = unOp match {
            case _: semantics.Not => ListBuffer(Eor(retReg, retReg, Imm16(true)))
            case _: semantics.Neg => ListBuffer(MoveNot(retReg, retReg))
            // Array size stored in the header of the pointer
            case _: semantics.Len => ListBuffer(Load(retReg, MemOffset(retReg)))
            // No-op becuase chars and int are stores in the same way internally
            case _: (semantics.Ord | semantics.Chr) => ListBuffer.empty
        }

        argInstrs ++ unOpInstrs
    }
}

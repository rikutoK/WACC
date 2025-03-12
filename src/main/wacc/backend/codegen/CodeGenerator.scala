package wacc.backend.codegen

import scala.collection.{mutable}
import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}
import scala.annotation.tailrec

class RegisterCtx() {
    var callerSavedArgs = RegisterCtx.allCallerSavedArgs
    var callerSavedGeneral = RegisterCtx.allCallerSavedGeneral
    var calleeSaved = RegisterCtx.allCalleeSaved
}

class FunctionCtx(var params: Option[List[Parameter]] = None)

object RegisterCtx {
    val allCallerSavedArgs: Array[Reg] = (0 to 7).map(XReg(_)).toArray
    val allCallerSavedGeneral: Array[Reg] = (9 to 15).map(XReg(_)).toArray
    val allCalleeSaved: Array[Reg] = (19 to 28).map(XReg(_)).toArray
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
        ListBuffer.from(this.flatMap { case (str, label) =>
            ListBuffer(Word(str.size), DefLabel(label), StringData(str))
        }) ++
            ListBuffer(Align(4))
    }
}

class BranchCtx(val scope: FunLabel, var counter: Int = 0)

class FileCtx(val name: String, val index: Int)
// case object FileCtx {
//     var fileIndex = 0
//     def apply(name: String) = {
//         fileIndex += 1
//         new FileCtx(name, fileIndex)
//     }
// } // TODO: auto-increments for files.

object CodeGenerator {
    type VarMemMap = mutable.Map[String, RegOrMem]
    type PredefinedFuns = mutable.Set[PredefinedFun]

    def generateAssembly(ast: Program, isMain: Boolean, enableGDB: Boolean = false)(using
        fileCtx: FileCtx
    ): List[Instruction] = {
        implicit val strLabelCtx: StringLabelCtx = StringLabelCtx()
        implicit val predefinedFuns: PredefinedFuns = mutable.Set()
        implicit val branchCtx: BranchCtx = BranchCtx(GlobalLabel.main)
        given debugCtx: Boolean = enableGDB

        val funAsm = ast.fs.flatMap(generateFromFun)

        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val functionCtx: FunctionCtx = FunctionCtx()
        val offset: Int = mapVarToMem(ast.main)

        val prologue = ListBuffer(
          Global(GlobalLabel.main),
          Dbg_Type(GlobalLabel.main, TypeSpecifier.Function),
          DefLabel(GlobalLabel.main),
          Dbg_DefLabel(FunctionBegin(0)),
          Dbg_Location(fileCtx.index, ast.main.head.pos),
          Dbg_CFIStart,
          Push(FP, LR),
          Dbg_CFIFrameAddressOffset(spAllign),
          Dbg_CFIOffset(FP, -spAllign),
          Dbg_CFIOffset(LR, -spAllign + 8),
          Move(FP, SP),
          Dbg_CFIFrameAddress(FP, 0),
          codegen.Sub(SP, SP, Imm(offset)), // Allocate stack space for local variables
          Dbg_CFIFrameAddressOffset(offset)
        ).?

        val epilogue = ListBuffer(
          Move(retReg, Imm(0)),
          Move(SP, FP),
          Dbg_CFIFrameAddress(FP, 0),
          Pop(FP, LR),
          Dbg_CFIRestore(LR),
          Dbg_CFIRestore(FP),
          Dbg_CFIFrameAddressOffset(0),
          codegen.Return,
          Dbg_CFIEnd,
          Dbg_DefLabel(FunctionEnd(0)),
          Dbg_Size(GlobalLabel.main)
        ).?

        val mainAsm =
            if (isMain) then prologue ++ generateFromStmts(ast.main) ++ epilogue
            else ListBuffer.empty

        val predefinedAsm = ListBuffer.from(predefinedFuns).flatMap(_.instructions)

        val debugInfo =
            if (enableGDB) then generateDebugInfo() ++ generateDebugAbbrev() else ListBuffer.empty

        (ListBuffer(Dbg_File(fileCtx.index, fileCtx.name), Data).? ++ strLabelCtx
            .generateLiterals() ++ ListBuffer(
          Text
        ) ++ mainAsm ++ funAsm ++ predefinedAsm ++ debugInfo).toList
    }

    extension (semType: SemType) {
        private def size: Int = (semType: @unchecked) match {
            case BoolST | CharST                          => 1
            case IntST                                    => 4
            case StringST | ? | ArrayST(_) | PairST(_, _) => 8 // Pointer type
        }
        private def regMode: (Reg) => Reg = (semType: @unchecked) match {
            case BoolST | CharST | IntST                  => _.toW
            case StringST | ? | ArrayST(_) | PairST(_, _) => _.toX // Pointer type
        }
    }

    extension (pairElem: PairElem) {
        private def offset: Int = pairElem match {
            case _: FstPairElem => 0
            case _: SndPairElem => 8
        }
    }

    /* Traverses through a list of statements to asign memory space to variables
       updated in varMemMap. Returns the 16 bytes aligned offset for the SP to
       decrement by */
    private[wacc] def mapVarToMem(stmts: Stmts)(implicit varToMem: VarMemMap): Int = {
        def memMapStmt(offset: Int, stmt: Stmt): Int = stmt match {
            case VarDeclaration(varType, Id(name, _), _) => {
                val byteAlignedOffset = roundUpToAllign(offset + varType.size, varType.size)
                varToMem(name) = Mem(FP, Imm(-byteAlignedOffset))
                byteAlignedOffset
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
        roundUpToAllign(offset, spAllign) // Round up to the nearest 16
    }

    /* Returns a list of register and memory location for each function argument and
       the sp offset alligned to 16 bytes */
    private def getParamsMemory(params: List[SemType]): (List[Reg], List[Mem], Int) = {
        val regList = argRegs.toList
        val (regParams, stackParams) = params.splitAt(regList.size)

        // 9th argument -> FP + 16, 10th -> FP + 20 etc.
        val (stackMems, fpOffset) = stackParams.foldLeft((ListBuffer[Mem](), FP.size + LR.size)) {
            case ((acc, fpOffset), semType) =>
                val size = semType.size
                val byteAllignFpOffset = roundUpToAllign(fpOffset, size)
                acc += Mem(FP, Imm(byteAllignFpOffset))
                (acc, byteAllignFpOffset + size)
        }

        (regList.take(regParams.size), stackMems.toList, roundUpToAllign(fpOffset, spAllign))
    }

    def saveCallerSavedArgs()(implicit
        functionCtx: FunctionCtx,
        varToMem: VarMemMap
    ): ListBuffer[Instruction] = {
        functionCtx.params match {
            case None => ListBuffer.empty
            case Some(params) =>
                var offset = ((params.size + 1) / 2) * (2 * XReg.size)

                val pushInstrs = params.zip(argRegs).grouped(2).map {
                    case List(
                          (Parameter(_, Id(name1, _)), reg1),
                          ((Parameter(_, Id(name2, _))), reg2)
                        ) => {
                        offset -= XReg.size
                        varToMem(name2) = Mem(ip0, Imm(offset))
                        offset -= XReg.size
                        varToMem(name1) = Mem(ip0, Imm(offset))
                        Push(reg1, reg2)
                    }
                    case List((Parameter(_, Id(name, _)), reg)) => {
                        offset -= 2 * XReg.size
                        varToMem(name) = Mem(ip0, Imm(offset))
                        Push(reg)
                    }
                    case _ => throw new MatchError("Unmatched case saveCallerSavedArgs")
                }

                ListBuffer.from(pushInstrs) ++ ListBuffer(Move(ip0, SP))
        }
    }

    def restoreCallerSavedArgs()(implicit
        functionCtx: FunctionCtx,
        varToMem: VarMemMap
    ): ListBuffer[Instruction] = {
        val popInstrs = functionCtx.params match {
            case None => ListBuffer.empty
            case Some(params) =>
                val popInstrs = params.zip(argRegs).grouped(2).map {
                    case List(
                          (Parameter(_, Id(name1, _)), reg1),
                          ((Parameter(_, Id(name2, _))), reg2)
                        ) => {
                        varToMem(name2) = reg2
                        varToMem(name1) = reg1
                        Pop(reg1, reg2)
                    }
                    case List((Parameter(_, Id(name, _)), reg)) => {
                        varToMem(name) = reg
                        Pop(reg)
                    }
                    case _ => throw new MatchError("Unmatched case restoreCallerSavedArgs")
                }

                ListBuffer.from(popInstrs).reverse
        }

        ListBuffer(Move(ip0, retReg)) ++ popInstrs
    }

    private def generateFromFun(fun: GeneralFun)(implicit
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        fileCtx: FileCtx,
        debugCtx: Boolean
    ): ListBuffer[Instruction] = {

        val (instrs, name, params, body, isLocal) = fun match {
            case Fun(true, _, Id(name, _), params, body) =>
                val label = LocalLabel(name)
                (ListBuffer(Global(label), DefLabel(label)), name, params, body, true)

            case Fun(false, _, Id(name, _), params, body) =>
                val label = LocalLabel(name)
                (ListBuffer(DefLabel(label)), name, params, body, true)

            case ExternalFun(_, Id(name, _), params, body) =>
                val label = ExternalLabel(name)
                (ListBuffer(Extern(label)), name, params, body, false)
        }

        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val functionCtx: FunctionCtx = FunctionCtx(Some(params))
        val spOffset = mapVarToMem(body)

        // Allocate memory to the parameters
        val (regs, mems, _) = getParamsMemory(params.map(_.paramType))
        params.zip(regs ++ mems).foreach { case (Parameter(_, Id(name, _)), regOrMem) =>
            varToMem(name) = regOrMem
        }

        regCtx.callerSavedArgs.drop(params.size)

        val funcLabel = LocalLabel(name)
        if (isLocal) {
            instrs ++
                ListBuffer(
                  Dbg_Type(funcLabel, TypeSpecifier.Function),
                  DefLabel(funcLabel),
                  Dbg_Location(fileCtx.index, fun.pos),
                  Dbg_CFIStart,
                  Push(FP, LR),
                  Dbg_CFIFrameAddressOffset(spAllign),
                  Dbg_CFIOffset(FP, -spAllign),
                  Dbg_CFIOffset(LR, -spAllign + 8),
                  Move(FP, SP),
                  Dbg_CFIFrameAddress(FP, 0)
                ).? ++
                SubImm(SP, SP, Imm(spOffset)) ++ // Byte allign SP
                ListBuffer(Dbg_CFIFrameAddressOffset(spOffset)).? ++
                generateFromStmts(body) ++ ListBuffer(Dbg_CFIEnd, Dbg_Size(funcLabel)).?
        } else {
            instrs
        }
    }

    private def generateFromStmts(stmts: semantics.Stmts)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        functionCtx: FunctionCtx,
        fileCtx: FileCtx,
        debugCtx: Boolean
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
        branchCtx: BranchCtx,
        functionCtx: FunctionCtx,
        fileCtx: FileCtx,
        debugCtx: Boolean
    ): ListBuffer[Instruction] = {
        def assignStmtGenerate(target: LValue, value: RValue): ListBuffer[Instruction] = {
            val assignInstrs = varStoredInReg(target) match {
                case Some(reg) => ListBuffer(Move(reg, calcReg1))
                case None =>
                    ListBuffer(Push(calcReg1)) ++ // Push the rvalue evaluated at X9
                        generateFromLValue(target, calcReg2) ++ // Get lvalue's address
                        ListBuffer(
                          Pop(calcReg1),
                          Store(calcReg1, Mem(calcReg2), target.semType)
                        )
            }

            generateFromRValue(value, calcReg1) ++ assignInstrs
        }

        def readGenerate(target: LValue): ListBuffer[Instruction] = {
            val func = target.semType match {
                case IntST  => ReadInt
                case CharST => ReadChar
                case _      => throw new MatchError("Unmatched case in readGenerate")
            }

            val (defaultValInstrs, assignInstrs) = varStoredInReg(target) match {
                case Some(reg) => (ListBuffer(Move(argRegs(0), reg)), ListBuffer(Move(reg, ip0)))
                case None =>
                    (
                      generateFromLValue(target, calcReg1) ++ ListBuffer(
                        Load(argRegs(0), Mem(calcReg1), target.semType),
                        Push(calcReg1)
                      ),
                      ListBuffer(
                        Pop(calcReg1),
                        Store(ip0, Mem(calcReg1), target.semType)
                      )
                    )
            }

            CallWithSaveArgs(defaultValInstrs, ListBuffer(Call(func.label))) ++
                assignInstrs
        }

        def ifStmtGenerate(cond: Expr, thenB: Stmts, elseB: Stmts): ListBuffer[Instruction] = {
            val elseBranch = BranchLabel()
            val condBranch = BranchLabel()

            return generateFromExpr(cond, calcReg1) ++ ListBuffer(
              Cmp(XZR, calcReg1),
              Branch(elseBranch, Cond.EQ)
            )
                ++ generateFromStmts(thenB) ++ ListBuffer(Branch(condBranch), DefLabel(elseBranch))
                ++ generateFromStmts(elseB) ++ ListBuffer(DefLabel(condBranch))
        }

        def whileStmtGenerate(cond: Expr, body: Stmts): ListBuffer[Instruction] = {
            val whileBranch = BranchLabel()
            val condBranch = BranchLabel()

            ListBuffer(Branch(condBranch), DefLabel(whileBranch)) ++ generateFromStmts(body)
                ++ ListBuffer(DefLabel(condBranch)) ++ generateFromExpr(cond, calcReg1)
                ++ ListBuffer(Cmp(calcReg1, Imm(true)), Branch(whileBranch, Cond.EQ))
        }
        ListBuffer(Dbg_Location(fileCtx.index, stmt.pos)).? ++ (stmt match {
            case stmt: semantics.Skip                     => ListBuffer.empty
            case semantics.VarDeclaration(_, name, value) => assignStmtGenerate(name, value)
            case semantics.Assign(target, value)          => assignStmtGenerate(target, value)
            case semantics.Read(target)                   => readGenerate(target)
            case semantics.Free(expr) =>
                CallWithSaveArgs(
                  generateFromExpr(expr, argRegs(0)),
                  expr.semType match {
                      case _: PairST => ListBuffer(Call(FreePair.label))
                      case _: ArrayST =>
                          ListBuffer(
                            codegen.Sub(argRegs(0), argRegs(0), Imm(IntST.size)),
                            Call(GlobalLabel.free)
                          )
                      case _ => throw new MatchError("Unmatched case in Free")
                  }
                )
            case semantics.Return(expr) =>
                generateFromExpr(expr, retReg) ++
                    ListBuffer(
                      Move(SP, FP),
                      Dbg_CFIFrameAddress(FP, 0),
                      Pop(FP, LR),
                      Dbg_CFIRestore(LR),
                      Dbg_CFIRestore(FP),
                      Dbg_CFIFrameAddressOffset(0),
                      codegen.Return
                    ).?
            case semantics.Exit(expr) =>
                CallWithSaveArgs(
                  generateFromExpr(expr, argRegs(0)),
                  ListBuffer(Call(GlobalLabel.exit))
                )
            case semantics.Print(ln, expr) => {
                val fun: PredefinedFun = (expr.semType: @unchecked) match {
                    case IntST                      => PrintInt
                    case CharST                     => PrintChar
                    case BoolST                     => PrintBool
                    case StringST | ArrayST(CharST) => PrintString
                    case _: PairST                  => PrintPointer
                    case _: ArrayST                 => PrintPointer
                }
                val funCallInstrs =
                    ListBuffer[Instruction](Call(fun.label)) ++ (if (ln)
                                                                     ListBuffer(Call(Println.label))
                                                                 else ListBuffer())
                CallWithSaveArgs(generateFromExpr(expr, argRegs(0)), funCallInstrs)
            }
            case semantics.If(cond, thenB, elseB) => ifStmtGenerate(cond, thenB, elseB)
            case semantics.While(cond, body)      => whileStmtGenerate(cond, body)
            case semantics.Block(statements)      => generateFromStmts(statements)
        })
    }

    private def generateFromExpr(expr: semantics.Expr, targetReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = expr match {
        case semantics.IntL(i)  => Move.moveImmediate(i, targetReg)
        case semantics.BoolL(b) => ListBuffer(Move(targetReg, Imm(b)))
        case semantics.CharL(c) => ListBuffer(Move(targetReg, Imm(c)))
        case semantics.StringL(v) => {
            val label = StrLabel(v)
            // Get the page bytes of the label and add the offset of the address
            ListBuffer(
              AddressPage(targetReg, label),
              codegen.Add(targetReg, targetReg, Lower12Bits(label))
            )
        }
        case semantics.NullPair(_) => ListBuffer(Move(targetReg, XZR))
        case semantics.Id(v, semType) =>
            varToMem(v) match {
                case reg: Reg => ListBuffer(Move(targetReg, reg))
                case mem: Mem => LoadSafe(targetReg, mem, semType)
            }
        case arrElem: semantics.ArrayElem =>
            generateFromLValue(arrElem, targetReg) ++ ListBuffer(
              Load(targetReg, Mem(targetReg), arrElem.semType)
            )
        case expr: semantics.UnOpApp  => generateFromUnOpApp(expr, targetReg)
        case expr: semantics.BinOpApp => generateFromBinOpApp(expr, targetReg)
    }

    private def generateFromLValue(lvalue: semantics.LValue, targetReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def idGenerate(arg: String)(implicit
            varToMem: VarMemMap
        ): ListBuffer[Instruction] =
            varToMem(arg) match {
                case Mem(reg, None) => ListBuffer(Move(targetReg, reg))
                case Mem(reg, Some(offset: Imm)) =>
                    AddImm(targetReg, reg, offset)
                case Mem(reg, Some(offset: Reg)) => ListBuffer(codegen.Add(targetReg, reg, offset))
                case x                           => throw new MatchError(s"${x.repr()}")
            }

        def arrayElemGenerate(arrayElem: ArrayElem): ListBuffer[Instruction] = {
            // Handle the case where base pointer is stored in register
            val arrBaseInstrs = varToMem(arrayElem.ref.v) match {
                case reg: Reg => ListBuffer(Move(calcReg1, reg))
                case mem: Mem => LoadSafe(calcReg1, mem, ArrayST(?))
            }

            // Pre: Array base pointer stored in X9 already
            @tailrec
            def arrayElemGenerateHelper(
                acc: ListBuffer[Instruction],
                arrayElem: ArrayElem
            ): ListBuffer[Instruction] =
                (arrayElem: @unchecked) match {
                    case ArrayElem(_, Nil, elemType) => acc ++ ListBuffer(Move(targetReg, calcReg1))
                    case a @ ArrayElem(id @ Id(v, ArrayST(elemType)), expr :: es, et) => {
                        val unfoldInstrs = ListBuffer(Push(calcReg1)) ++
                            generateFromExpr(expr, calcReg2) ++
                            ListBuffer(
                              Pop(calcReg1),
                              Cmp(calcReg2, Imm(0)),
                              // If index < 0 bounds move index to X1 for function call
                              CondSelect(
                                argRegs(1),
                                calcReg2,
                                argRegs(1),
                                Cond.LT
                              ),
                              Branch(OutOfBoundsError.label, Cond.LT),
                              LoadUnscaled(
                                tempReg.toW,
                                Mem(calcReg1, Imm(-IntST.size))
                              ), // Load array size to W8
                              Cmp(calcReg2.toW, tempReg.toW),
                              // If index >= size move index to X1 for function call
                              CondSelect(
                                argRegs(1),
                                calcReg2,
                                argRegs(1),
                                Cond.GE
                              ),
                              Branch(OutOfBoundsError.label, Cond.GE),
                              // X9 = X9 + X10 * size of type
                              codegen.Add(
                                calcReg1,
                                calcReg1,
                                ShiftedReg(
                                  calcReg2,
                                  Shift.LSL,
                                  Imm(Integer.numberOfTrailingZeros(elemType.size))
                                )
                              )
                            ) ++ (es match {
                                case Nil => ListBuffer.empty
                                case _   => ListBuffer(Load(calcReg1, Mem(calcReg1)))
                            })

                        arrayElemGenerateHelper(
                          acc ++ unfoldInstrs,
                          ArrayElem(Id(v, elemType)(id.pos), es, et)(a.pos)
                        )
                    }
                }

            arrayElemGenerateHelper(arrBaseInstrs, arrayElem)
        }

        def pairElemGenerate(pairElem: PairElem): ListBuffer[Instruction] = {
            def pairInstrs(reg: Reg): ListBuffer[Instruction] =
                ListBuffer(
                  // Null pointer dereference check
                  Cmp(reg, XZR),
                  Branch(NullError.label, Cond.EQ),
                  codegen.Add(targetReg, reg, Imm(pairElem.offset))
                )

            varStoredInReg(pairElem.arg) match {
                case Some(reg) => pairInstrs(reg)
                case None =>
                    generateFromLValue(pairElem.arg, calcReg1) ++ ListBuffer(
                      Load(calcReg1, Mem(calcReg1))
                    ) ++ pairInstrs(calcReg1)
            }

        }

        (lvalue: @unchecked) match {
            case semantics.Id(v, _)             => idGenerate(v)
            case arrayElem: semantics.ArrayElem => arrayElemGenerate(arrayElem)
            case p: PairElem                    => pairElemGenerate(p)
        }
    }

    private def generateFromRValue(rvalue: semantics.RValue, targetReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        functionCtx: FunctionCtx
    ): ListBuffer[Instruction] = {
        def funCallGenerate(funCall: FunCall): ListBuffer[Instruction] = {
            val FunCall(Id(id, _), exprs, semType) = funCall

            val (regs, mems, fpOffset) = getParamsMemory(exprs.map(_.semType))

            val (regExprs, memExprs) = exprs.splitAt(regs.size)

            val fpSpOffset = FP.size + LR.size
            val spOffset = fpOffset - fpSpOffset

            CallWithSaveArgs(
              SubImm(SP, SP, Imm(spOffset)) ++
                  regExprs.zip(regs).flatMap(generateFromExpr(_, _)) ++
                  mems.map {
                      case Mem(FP, Some(Imm(offset))) => Mem(SP, Imm(offset - fpSpOffset))
                      case _ => throw new MatchError("Unmatched case in getParamsMemory")
                  }.zip(memExprs)
                      .flatMap { case (mem, expr) =>
                          generateFromExpr(expr, calcReg1) ++ StoreSafe(calcReg1, mem, expr.semType)
                      },
              ListBuffer(Call(LocalLabel(id)))
            ) ++ ListBuffer(Move(targetReg, ip0))
        }

        def pairElemGenerate(pairElem: PairElem): ListBuffer[Instruction] =
            // Evaluate the pointer of pairelem to targetReg
            generateFromLValue(pairElem, targetReg) ++
                // Dereference the pointer and load the value
                ListBuffer(
                  Load(targetReg, Mem(targetReg), pairElem.semType)
                )

        def arrayLiteralGenerate(literal: ArrayL): ListBuffer[Instruction] = {
            val (exprs, elemT) = literal match {
                case ArrayL(exprs, ArrayST(elemT)) => (exprs, elemT)
                case ArrayL(exprs, StringST)       => (exprs, CharST)
                case _ => throw new MatchError("Unmatched case in arrayLiteralGenerate")
            }

            // Pre: Array base pointer already stored in X8
            def storeExprToMem(expr: Expr): ListBuffer[Instruction] =
                ListBuffer(Push(tempReg)) ++
                    generateFromExpr(expr, calcReg1) ++
                    ListBuffer(
                      Pop(tempReg),
                      Store(calcReg1, Mem(tempReg), expr.semType), // Store expr to array
                      codegen.Add(tempReg, tempReg, Imm(elemT.size)) // Increment by elemT size
                    )

            CallWithSaveArgs(
              // 4 bytes for size + array length * elem size
              Move.moveImmediate(IntST.size + exprs.size * elemT.size, argRegs(0)),
              ListBuffer(Call(Malloc.label))
            ) ++
                ListBuffer(Move(tempReg, ip0)) ++ // Move array base pointer to temp reg
                Move.moveImmediate(exprs.size, calcReg1) ++
                ListBuffer(
                  Store(calcReg1.toW, Mem(tempReg)), // Store the length to the first 4 bytes
                  codegen.Add(tempReg, tempReg, Imm(IntST.size)),
                  Push(tempReg)
                ) ++
                exprs.flatMap(storeExprToMem) ++
                ListBuffer(
                  Pop(targetReg) // Move the array base pointer to target
                )
        }

        def arraySLGenerate(literal: ArraySL): ListBuffer[Instruction] = {
            val (size, semType) = literal match {
                case ArraySL(s, _type) => (s, _type)
            }

            generateFromExpr(size, calcReg1) ++
                ListBuffer[Instruction](
                  Push(tempReg),
                  Move(tempReg, calcReg1)
                ) ++ Move.moveImmediate(IntST.size, calcReg1)
                ++ Move.moveImmediate(semType.size, calcReg2)
                // tempReg = size, calcReg1 = IntType size, calcReg2 = ArrayType size
                ++ CallWithSaveArgs(
                  MulWithOverFlow(argRegs(0).toW, tempReg.toW, calcReg2.toW)
                      ++ AddWithOverFlow(argRegs(0), calcReg1, argRegs(0)),
                  ListBuffer[Instruction](Call(Malloc.label))
                ) ++
                // Move array size to calcReg1 and move array base pointer to temp reg
                ListBuffer(Move(calcReg1, tempReg), Move(tempReg, ip0)) ++
                ListBuffer(
                  Store(calcReg1.toW, Mem(tempReg)), // Store the length to the first 4 bytes
                  codegen.Add(tempReg, tempReg, Imm(IntST.size)),
                  Move(targetReg, tempReg)
                )
        }

        def pairLiteralGenerate(literal: PairL): ListBuffer[Instruction] = {
            // Pre: Memory location of pair already stored in ip0
            def storeExprToMem(expr: Expr, isFst: Boolean): ListBuffer[Instruction] =
                generateFromExpr(expr, calcReg1) ++ ListBuffer(
                  Store(calcReg1, Mem(ip0, Imm(if (isFst) 0 else 8)))
                )

            CallWithSaveArgs(
              ListBuffer(Move(argRegs(0), Imm(PairST(?, ?).size))),
              ListBuffer(Call(Malloc.label))
            ) ++
                storeExprToMem(literal.firstV, true) ++
                storeExprToMem(literal.secondV, false) ++
                ListBuffer(
                  // Store the pair pointer to return register
                  Move(targetReg, ip0)
                )
        }

        rvalue match {
            case e: Expr              => generateFromExpr(e, targetReg)
            case f: semantics.FunCall => funCallGenerate(f)
            case p: PairElem          => pairElemGenerate(p)
            case a: semantics.ArrayL  => arrayLiteralGenerate(a)
            case s: semantics.ArraySL => arraySLGenerate(s)
            case p: semantics.PairL   => pairLiteralGenerate(p)
        }
    }

    private def generateFromBinOpApp(binOp: semantics.BinOpApp, targetReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def generate(binOpInstrs: ListBuffer[Instruction]): ListBuffer[Instruction] = {
            generateFromExpr(binOp.arg1, calcReg1) ++
                ListBuffer(Push(calcReg1)) ++
                generateFromExpr(binOp.arg2, calcReg2) ++
                ListBuffer(Pop(calcReg1)) ++
                binOpInstrs
        }

        def cmpFlagsToRegVal(cond: Cond, regMode: (Reg) => Reg): ListBuffer[Instruction] =
            ListBuffer(
              Cmp(regMode(calcReg1), regMode(calcReg2)),
              Cset(targetReg.toW, cond)
            )

        // X9 := arg1, X10 := arg2, res := X9
        val binOpInstrs = binOp match {
            case _: semantics.Mul => MulWithOverFlow(targetReg.toW, calcReg1.toW, calcReg2.toW)
            case _: semantics.Div => DivWithZeroErr(targetReg.toW, calcReg1.toW, calcReg2.toW)
            case _: semantics.Mod => ModWithZeroErr(targetReg.toW, calcReg1.toW, calcReg2.toW)
            case _: semantics.Add => AddWithOverFlow(targetReg.toW, calcReg1.toW, calcReg2.toW)
            case _: semantics.Sub => SubWithOverFlow(targetReg.toW, calcReg1.toW, calcReg2.toW)
            case _: semantics.Gt  => cmpFlagsToRegVal(Cond.GT, _.toW)
            case _: semantics.Geq => cmpFlagsToRegVal(Cond.GE, _.toW)
            case _: semantics.Lt  => cmpFlagsToRegVal(Cond.LT, _.toW)
            case _: semantics.Leq => cmpFlagsToRegVal(Cond.LE, _.toW)
            case _: semantics.Eq  => cmpFlagsToRegVal(Cond.EQ, binOp.arg1.semType.regMode)
            case _: semantics.Neq => cmpFlagsToRegVal(Cond.NE, binOp.arg1.semType.regMode)
            case _: semantics.And =>
                ListBuffer(codegen.And(targetReg.toW, calcReg1.toW, calcReg2.toW))
            case _: semantics.Or =>
                ListBuffer(codegen.Orr(targetReg.toW, calcReg1.toW, calcReg2.toW))
        }

        generate(binOpInstrs)
    }

    private def generateFromUnOpApp(unOp: semantics.UnOpApp, targetReg: Reg)(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        val argInstrs = generateFromExpr(unOp.arg, targetReg)

        val unOpInstrs = unOp match {
            case _: semantics.Not => ListBuffer(Eor(targetReg.toW, targetReg.toW, Imm(true)))
            case _: semantics.Neg => NegWithOverFlow(targetReg.toW, targetReg.toW)
            // Array size stored in the header of the pointer
            case _: semantics.Len =>
                ListBuffer(Load(targetReg.toW, Mem(targetReg, Imm(-IntST.size))))
            // No-op becuase chars and int are stores in the same way internally
            case _: semantics.Chr =>
                ListBuffer(
                  Push(argRegs(1)),
                  Move(argRegs(1).toW, targetReg.toW),
                  Tst(argRegs(1).toW, Imm(0xffffff80)), // Check that its within 7 bits for ASCII
                  Branch(BadCharError.label, Cond.NE),
                  Pop(argRegs(1))
                )
            case _: semantics.Ord => ListBuffer.empty
        }

        argInstrs ++ unOpInstrs
    }
}

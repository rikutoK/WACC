package wacc.backend.codegen

import scala.collection.{mutable}
import scala.collection.mutable.ListBuffer

import wacc.frontend.{semantics}
import wacc.frontend.semantics.*
import wacc.backend.{codegen}
import scala.annotation.tailrec

class RegisterCtx() {
    private val callerSavedArgs =
        RegisterCtx.allCallerSavedArgs.map((_, ListBuffer[Id]())) // Used for function arguments
    private var callerSavedArgsIndex = 0

    private val calleeSaved = RegisterCtx.allCalleeSaved // Used for local variables
    private var calleeSavedIndex = 0

    def getNextCallerSavedArgsReg(): Option[(Reg, ListBuffer[Id])] = {
        if (callerSavedArgsIndex < callerSavedArgs.size) {
            val (reg, ids) = callerSavedArgs(callerSavedArgsIndex)
            callerSavedArgsIndex += 1
            Some((reg, ids))
        } else {
            None
        }
    }

    def isCallerSavedArgsRegUsed: Boolean = callerSavedArgsIndex > 0

    def dropCallerSavedArgsReg(n: Int): Unit = {
        callerSavedArgsIndex += n
    }

    def pushCallerSavedArgs()(implicit
        varToMem: VarMemMap
    ): ListBuffer[Instruction] = {
        var offset = ((callerSavedArgsIndex + 1) / 2) * (2 * XReg.size)

        val pushInstrs = mapToInstrs(
          callerSavedArgs,
          callerSavedArgsIndex,
          {
              case ((reg1, ids1), (reg2, ids2)) => {
                  offset -= XReg.size
                  ids2.foreach { case Id(name, _) => varToMem(name) = Mem(ip0, Imm(offset)) }
                  offset -= XReg.size
                  ids1.foreach { case Id(name, _) => varToMem(name) = Mem(ip0, Imm(offset)) }
                  Push(reg1, reg2)
              }
          },
          {
              case (reg, ids) => {
                  offset -= 2 * XReg.size
                  ids.foreach { case Id(name, _) => varToMem(name) = Mem(ip0, Imm(offset)) }
                  Push(reg)
              }
          }
        )

        pushInstrs ++ (if (isCallerSavedArgsRegUsed) ListBuffer(Move(ip0, SP))
                       else ListBuffer.empty)
    }

    def popCallerSavedArgs()(implicit
        varToMem: VarMemMap
    ): ListBuffer[Instruction] = {
        var offset = ((callerSavedArgsIndex + 1) / 2) * (2 * XReg.size)

        val popInstrs = mapToInstrs(
          callerSavedArgs,
          callerSavedArgsIndex,
          {
              case ((reg1, ids1), (reg2, ids2)) => {
                  offset -= XReg.size
                  ids2.foreach { case Id(name, _) => varToMem(name) = reg2 }
                  offset -= XReg.size
                  ids1.foreach { case Id(name, _) => varToMem(name) = reg1 }
                  Pop(reg1, reg2)
              }
          },
          {
              case (reg, ids) => {
                  offset -= 2 * XReg.size
                  ids.foreach { case Id(name, _) => varToMem(name) = reg }
                  Pop(reg)
              }
          }
        ).reverse

        ListBuffer(Move(ip0, retReg)) ++ popInstrs
    }

    def getNextCalleSavedReg(): Option[Reg] = {
        if (calleeSavedIndex < calleeSaved.size) {
            val reg = calleeSaved(calleeSavedIndex)
            calleeSavedIndex += 1
            Some(reg)
        } else {
            None
        }
    }

    private def mapToInstrs[T](
        regs: Array[T],
        size: Int,
        doubleArgBuilder: (T, T) => Instruction,
        singleRegBuilder: (T) => Instruction
    ): ListBuffer[Instruction] =
        ListBuffer.from(
          regs.take(size).grouped(2).map {
              case Array(r1, r2) => doubleArgBuilder(r1, r2)
              case Array(r)      => singleRegBuilder(r)
              case _             => throw new MatchError("Unmatched case in mapToInstrs")
          }
        )

    def pushCalleeSavedRegsInstrs: ListBuffer[Instruction] =
        mapToInstrs(calleeSaved, calleeSavedIndex, Push(_, _), Push(_))
    def popCalleeSavedRegsInstrs: ListBuffer[Instruction] =
        mapToInstrs(calleeSaved, calleeSavedIndex, Pop(_, _), Pop(_)).reverse
}

object RegisterCtx {
    val allCallerSavedArgs: Array[Reg] = (0 to 7).map(XReg(_)).toArray
    val allCallerSavedGeneral: List[Reg] = (9 to 15).map(XReg(_)).toList.diff(calcRegs.toSeq)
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

class ExtFlags(var optimise: Boolean, var debug: Boolean)

class FileCtx(val name: String, val index: Int)

type VarMemMap = mutable.Map[String, RegOrMem]

object CodeGenerator {
    type ConstExprMap = mutable.Map[String, Expr]
    type PredefinedFuns = mutable.Set[PredefinedFun]

    def generateAssembly(
        ast: Program,
        isMain: Boolean,
        enableExts: ExtFlags = ExtFlags(false, false)
    )(using
        fileCtx: FileCtx
    ): List[Instruction] = {
        implicit val strLabelCtx: StringLabelCtx = StringLabelCtx()
        implicit val predefinedFuns: PredefinedFuns = mutable.Set()
        implicit val branchCtx: BranchCtx = BranchCtx(GlobalLabel.main)
        implicit val extFlags: ExtFlags = enableExts

        implicit val constExprMap: ConstExprMap = mutable.Map()

        var newAst: Program = ast

        if (extFlags.optimise) {
            genConstExprMap(ast)
            newAst = substituteConsts(ast)
        }

        val funAsm = newAst.fs.flatMap(generateFromFun)

        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        val offset: Int = mapVarToMem(newAst.main)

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
        ).?(extFlags.debug) ++ regCtx.pushCalleeSavedRegsInstrs

        val epilogue = regCtx.popCalleeSavedRegsInstrs ++ ListBuffer(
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
        ).?(extFlags.debug)

        val mainAsm =
            if (isMain) then prologue ++ generateFromStmts(newAst.main) ++ epilogue
            else ListBuffer.empty

        val predefinedAsm = ListBuffer.from(predefinedFuns).flatMap(_.instructions)

        val debugInfo =
            if (extFlags.debug) then generateDebugInfo() ++ generateDebugAbbrev()
            else ListBuffer.empty

        (ListBuffer(Dbg_File(fileCtx.index, fileCtx.name), Data).?(extFlags.debug) ++ strLabelCtx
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
    private[wacc] def mapVarToMem(
        stmts: Stmts
    )(implicit varToMem: VarMemMap, regCtx: RegisterCtx): Int = {
        def memMapStmt(offset: Int, stmt: Stmt): Int = stmt match {
            case VarDeclaration(varType, id @ Id(name, _), _) => {
                regCtx
                    .getNextCalleSavedReg() // First try to allocate a callee saved register
                    .map(reg =>
                        varToMem(name) = reg
                        offset
                    )
                    .orElse(
                      regCtx
                          .getNextCallerSavedArgsReg() // Try to allocate any unused argument registers
                          .map { case (reg, ids) =>
                              ids += id
                              varToMem(name) = reg
                              offset
                          }
                    )
                    .getOrElse {
                        // Allocate to stack
                        val byteAlignedOffset = roundUpToAllign(offset + varType.size, varType.size)
                        varToMem(name) = Mem(FP, Imm(-byteAlignedOffset))
                        byteAlignedOffset
                    }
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

    /* add all SemAST constants and their expressions to the map */
    private[wacc] def genConstExprMap(ast: Program)(implicit constExprMap: ConstExprMap): Unit = {
        def constMapStmt(stmt: Stmt): Unit = stmt match {
            case VarDeclaration(_, Id(name, _), e: Expr) => {
                constExprMap(name) = e
            }
            // remove if redeclared, read, or 'x = x' case as this breaks const evaluation
            case Assign(Id(name, _), e) => {
                if (constExprMap.contains(name)) {
                    constExprMap.remove(name)
                }
            }
            case Read(Id(name, _)) => {
                if (constExprMap.contains(name)) {
                    constExprMap.remove(name)
                }
            }
            case wacc.frontend.semantics.If(_, thenB, elseB) => {
                constMapStmts(thenB)
                constMapStmts(elseB)
            }
            case While(_, body) => constMapStmts(body)
            case Block(body)    => constMapStmts(body)
            case _              =>
        }

        def constMapStmts(stmts: Stmts): Unit = stmts.map(constMapStmt)

        def constMapFunBody(f: GeneralFun): Unit = f match {
            case Fun(_, _, _, _, b)      => constMapStmts(b)
            case ExternalFun(_, _, _, b) => constMapStmts(b)
        }

        constMapStmts(ast.main)
        ast.fs.map(constMapFunBody)

        evalConstExprMap()
    }

    // eval RHS of consts - no circular dependencies as consts are never LValues outside Dec
    private[wacc] def evalConstExprMap()(implicit constExprMap: ConstExprMap): Unit = {
        def evalConst(s: String, e: Expr): Unit = {
            maybeConstExpr(e) match {
                case Some(e2: Expr) => constExprMap(s) = e2
                case None           => constExprMap.remove(s)
            }
        }
        constExprMap.map(evalConst)
    }

    // parse the SemAST and substitute consts into exprs
    private[wacc] def substituteConsts(
        ast: Program
    )(implicit constExprMap: ConstExprMap): Program = {
        def constRepStmt(stmt: Stmt): Stmt = stmt match {

            case Assign(id, e: Expr) =>
                maybeConstExpr(e) match {
                    case Some(e2) => Assign(id, e2)(stmt.pos)
                    case None     => Assign(id, e)(stmt.pos)
                }
            case Return(e: Expr) =>
                maybeConstExpr(e) match {
                    case Some(e2) => Return(e2)(stmt.pos)
                    case None     => Return(e)(stmt.pos)
                }
            case Exit(e: Expr) =>
                maybeConstExpr(e) match {
                    case Some(e2) => Exit(e2)(stmt.pos)
                    case None     => Exit(e)(stmt.pos)
                }
            case Print(b: Boolean, e: Expr) =>
                maybeConstExpr(e) match {
                    case Some(e2) => Print(b, e2)(stmt.pos)
                    case None     => Print(b, e)(stmt.pos)
                }

            case wacc.frontend.semantics.If(t, thenB, elseB) =>
                wacc.frontend.semantics.If(t, constRepStmts(thenB), constRepStmts(elseB))(stmt.pos)
            case wacc.frontend.semantics.While(t, body) =>
                wacc.frontend.semantics.While(t, constRepStmts(body))(stmt.pos)
            case wacc.frontend.semantics.Block(body) =>
                wacc.frontend.semantics.Block(constRepStmts(body))(stmt.pos)
            case x => x
        }

        def constRepStmts(stmts: Stmts): Stmts = stmts.map(constRepStmt)

        def constRepFunBody(f: GeneralFun): GeneralFun = f match {
            case Fun(p, rt, id, ps, b)      => Fun(p, rt, id, ps, constRepStmts(b))(f.pos)
            case ExternalFun(rt, id, ps, b) => ExternalFun(rt, id, ps, constRepStmts(b))(f.pos)
        }

        ast match {
            case Program(fs, main) => Program(fs.map(constRepFunBody), constRepStmts(main))(ast.pos)
        }
    }

    // will check if a condition (expr) is a constant bool, otherwise return None
    def maybeConstCond(e: Expr)(implicit constExprMap: ConstExprMap): Option[Boolean] =
        maybeConstExpr(e) match {
            case Some(semantics.BoolL(b)) => Some(b)
            case _                        => None
        }

    // evaluates an expression if it is constant, otherwise return None
    def maybeConstExpr(e: Expr)(implicit constExprMap: ConstExprMap): Option[Expr] = {
        def maybeEvalId(x: Id): Option[Expr] = x match {
            case Id(v, _) => {
                if (constExprMap.contains(v)) {
                    Some(constExprMap(v))
                } else {
                    None
                }
            }
        }

        def maybeEvalUnOpApp(x: Expr): Option[Expr] = x match {
            case Not(arg, _) => {
                maybeConstExpr(arg) match {
                    case Some(a @ semantics.BoolL(b)) => Some(semantics.BoolL(!b)(a.pos))
                    case _                            => None
                }
            }
            case Neg(arg, _) => {
                maybeConstExpr(arg) match {
                    case Some(a @ semantics.IntL(i)) => Some(semantics.IntL(-i)(a.pos))
                    case _                           => None
                }
            }
            case Ord(arg, _) => {
                maybeConstExpr(arg) match {
                    case Some(a @ semantics.CharL(c)) =>
                        Some(semantics.IntL(c.toInt)(a.pos))
                    case _ => None
                }
            }
            case Chr(arg, _) => {
                maybeConstExpr(arg) match {
                    case Some(a @ semantics.IntL(i)) =>
                        Some(semantics.CharL(i.toChar)(a.pos))
                    case _ => None
                }
            }
            case _ => None
        }

        def maybeEvalBinOpApp(x: Expr): Option[Expr] = x match {
            case Mul(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(i1)), Some(b @ semantics.IntL(i2))) =>
                        Some(semantics.IntL(i1 * i2)(a.pos))
                    case _ => None
                }
            }
            case Div(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(i1)), Some(b @ semantics.IntL(i2))) =>
                        if (i2 == 0) {
                            None
                        } else {
                            Some(semantics.IntL(i1 / i2)(a.pos))
                        }
                    case _ => None
                }
            }
            case Mod(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(i1)), Some(b @ semantics.IntL(i2))) =>
                        if (i2 == 0) {
                            None
                        } else {
                            Some(semantics.IntL(i1 % i2)(a.pos))
                        }
                    case _ => None
                }
            }
            case Add(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(i1)), Some(b @ semantics.IntL(i2))) =>
                        Some(semantics.IntL(i1 + i2)(a.pos))
                    case _ => None
                }
            }
            case Sub(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(i1)), Some(b @ semantics.IntL(i2))) =>
                        Some(semantics.IntL(i1 - i2)(a.pos))
                    case _ => None
                }
            }
            case Gt(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(x1)), Some(b @ semantics.IntL(x2))) =>
                        Some(semantics.BoolL(x1 > x2)(a.pos))
                    case (Some(a @ semantics.CharL(x1)), Some(b @ semantics.CharL(x2))) =>
                        Some(semantics.BoolL(x1 > x2)(a.pos))
                    case _ => None
                }
            }
            case Geq(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(x1)), Some(b @ semantics.IntL(x2))) =>
                        Some(semantics.BoolL(x1 >= x2)(a.pos))
                    case (Some(a @ semantics.CharL(x1)), Some(b @ semantics.CharL(x2))) =>
                        Some(semantics.BoolL(x1 >= x2)(a.pos))
                    case _ => None
                }
            }
            case lt @ Lt(arg1, arg2, t) => {
                maybeConstExpr(Geq(arg1, arg2, t)(lt.pos)) match {
                    case Some(a @ semantics.BoolL(b)) =>
                        Some(semantics.BoolL(!b)(a.pos))
                    case _ => None
                }
            }
            case leq @ Leq(arg1, arg2, t) => {
                maybeConstExpr(Gt(arg1, arg2, t)(leq.pos)) match {
                    case Some(a @ semantics.BoolL(b)) =>
                        Some(semantics.BoolL(!b)(a.pos))
                    case _ => None
                }
            }
            case Eq(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.IntL(x1)), Some(b @ semantics.IntL(x2))) =>
                        Some(semantics.BoolL(x1 == x2)(a.pos))
                    case (Some(a @ semantics.CharL(x1)), Some(b @ semantics.CharL(x2))) =>
                        Some(semantics.BoolL(x1 == x2)(a.pos))
                    case (Some(a @ semantics.BoolL(x1)), Some(b @ semantics.BoolL(x2))) =>
                        Some(semantics.BoolL(x1 == x2)(a.pos))
                    case (
                          Some(a @ semantics.StringL(x1)),
                          Some(b @ semantics.StringL(x2))
                        ) =>
                        Some(semantics.BoolL(x1 == x2)(a.pos))
                    case _ => None
                }
            }
            case n @ Neq(arg1, arg2, t) => {
                maybeConstExpr(Eq(arg1, arg2, t)(n.pos)) match {
                    case Some(a @ semantics.BoolL(b)) =>
                        Some(semantics.BoolL(!b)(a.pos))
                    case _ => None
                }
            }
            case And(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.BoolL(i1)), Some(b @ semantics.BoolL(i2))) =>
                        Some(semantics.BoolL(i1 && i2)(a.pos))
                    case _ => None
                }
            }
            case Or(arg1, arg2, _) => {
                (maybeConstExpr(arg1), maybeConstExpr(arg2)) match {
                    case (Some(a @ semantics.BoolL(i1)), Some(b @ semantics.BoolL(i2))) =>
                        Some(semantics.BoolL(i1 || i2)(a.pos))
                    case _ => None
                }
            }

            case _ => None
        }

        return e match {
            case b: semantics.BoolL    => Some(b)
            case i: semantics.IntL     => Some(i)
            case c: semantics.CharL    => Some(c)
            case s: semantics.StringL  => Some(s)
            case x: semantics.Id       => maybeEvalId(x)
            case x: semantics.UnOpApp  => maybeEvalUnOpApp(x)
            case x: semantics.BinOpApp => maybeEvalBinOpApp(x)

            case _ => None
        }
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

    private def generateFromFun(fun: GeneralFun)(implicit
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        fileCtx: FileCtx,
        extFlags: ExtFlags,
        constExprMap: ConstExprMap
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

        // Allocate memory to the parameters
        val (regs, mems, _) = getParamsMemory(params.map(_.paramType))
        val (regParams, memParams) = params.splitAt(regs.size)
        regParams.foreach { case Parameter(_, id @ Id(name, _)) =>
            val (reg, ids) = regCtx.getNextCallerSavedArgsReg().get
            varToMem(name) = reg
            ids += id
        }
        memParams.zip(mems).foreach { case (Parameter(_, Id(name, _)), mem) =>
            varToMem(name) = mem
        }

        // Allocate memory to the local variables
        val spOffset = mapVarToMem(body)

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
                ).?(extFlags.debug) ++
                SubImm(SP, SP, Imm(spOffset)) ++ // Byte allign SP
                regCtx.pushCalleeSavedRegsInstrs ++
                ListBuffer(Dbg_CFIFrameAddressOffset(spOffset)).?(extFlags.debug) ++
                generateFromStmts(body) ++ ListBuffer(Dbg_CFIEnd, Dbg_Size(funcLabel)).?(
                  extFlags.debug
                )
        } else {
            instrs
        }
    }

    private def generateFromStmts(stmts: semantics.Stmts)(implicit
        varToMem: VarMemMap,
        constExprMap: ConstExprMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        fileCtx: FileCtx,
        extFlags: ExtFlags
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
        constExprMap: ConstExprMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        fileCtx: FileCtx,
        extFlags: ExtFlags
    ): ListBuffer[Instruction] = {
        def assignStmtGenerate(target: LValue, value: RValue): ListBuffer[Instruction] = {
            val (rvalueReg, lvalueReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                case r1 :: r2 :: rs => (r1, r2, rs)
                case r :: Nil       => (r, calcReg1, Nil)
                case Nil            => (calcReg1, calcReg2, Nil)
            }

            val assignInstrs = varStoredInReg(target) match {
                case Some(reg) => ListBuffer(Move(reg, rvalueReg, target.semType))
                case None =>
                    generateFromLValue(target, lvalueReg, regs) ++
                        ListBuffer(Store(rvalueReg, Mem(lvalueReg), target.semType))
            }

            generateFromRValue(value, rvalueReg, lvalueReg :: regs) ++ assignInstrs
        }

        def readGenerate(target: LValue): ListBuffer[Instruction] = {
            val func = target.semType match {
                case IntST  => ReadInt
                case CharST => ReadChar
                case _      => throw new MatchError("Unmatched case in readGenerate")
            }

            val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                case r :: rs => (r, rs)
                case Nil     => (calcReg1, Nil)
            }

            lazy val (defaultValInstrs, assignInstrs) = varStoredInReg(target) match {
                case Some(reg) =>
                    (
                      ListBuffer(Move(argRegs(0), reg, target.semType)),
                      ListBuffer(Move(reg, ip0, target.semType))
                    )
                case None =>
                    (
                      generateFromLValue(target, targetReg, regs) ++ ListBuffer(
                        Load(argRegs(0), Mem(targetReg), target.semType),
                        Push(targetReg)
                      ),
                      ListBuffer(
                        Pop(targetReg),
                        Store(ip0, Mem(targetReg), target.semType)
                      )
                    )
            }

            CallWithSaveArgs(defaultValInstrs, ListBuffer(Call(func.label))) ++
                assignInstrs
        }

        def ifStmtGenerate(cond: Expr, thenB: Stmts, elseB: Stmts)(implicit
            extFlags: ExtFlags
        ): ListBuffer[Instruction] =
            if (extFlags.optimise) {
                maybeConstCond(cond) match {
                    case Some(true)  => generateFromStmts(thenB)
                    case Some(false) => generateFromStmts(elseB)
                    case None        => ifStmtGenerateRegular(cond, thenB, elseB)
                }
            } else {
                ifStmtGenerateRegular(cond, thenB, elseB)
            }

        def ifStmtGenerateRegular(cond: Expr, thenB: Stmts, elseB: Stmts)(implicit
            extFlags: ExtFlags
        ): ListBuffer[Instruction] = {
            val elseBranch = BranchLabel()
            val condBranch = BranchLabel()

            val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                case r :: rs => (r, rs)
                case Nil     => (calcReg1, Nil)
            }

            generateFromExpr(cond, targetReg, regs) ++ ListBuffer(
              Cmp(XZR, targetReg),
              Branch(elseBranch, Cond.EQ)
            )
                ++ generateFromStmts(thenB) ++ ListBuffer(
                  Branch(condBranch),
                  DefLabel(elseBranch)
                )
                ++ generateFromStmts(elseB) ++ ListBuffer(DefLabel(condBranch))
        }

        def whileStmtGenerate(cond: Expr, body: Stmts): ListBuffer[Instruction] =
            if (maybeConstCond(cond) == Some(false) && extFlags.optimise) {
                ListBuffer()
            } else {
                whileStmtGenerateRegular(cond, body)
            }

        def whileStmtGenerateRegular(cond: Expr, body: Stmts): ListBuffer[Instruction] = {
            val whileBranch = BranchLabel()
            val condBranch = BranchLabel()

            val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                case r :: rs => (r, rs)
                case Nil     => (calcReg1, Nil)
            }

            ListBuffer(Branch(condBranch), DefLabel(whileBranch)) ++ generateFromStmts(body)
                ++ ListBuffer(DefLabel(condBranch)) ++ generateFromExpr(cond, targetReg, regs)
                ++ ListBuffer(Cmp(targetReg, Imm(true)), Branch(whileBranch, Cond.EQ))
        }
        ListBuffer(Dbg_Location(fileCtx.index, stmt.pos)).?(extFlags.debug) ++ (stmt match {
            case stmt: semantics.Skip                     => ListBuffer.empty
            case semantics.VarDeclaration(_, name, value) => assignStmtGenerate(name, value)
            case semantics.Assign(target, value)          => assignStmtGenerate(target, value)
            case semantics.Read(target)                   => readGenerate(target)
            case semantics.Free(expr) =>
                CallWithSaveArgs(
                  if (regCtx.isCallerSavedArgsRegUsed) {
                      val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                          case r :: rs => (r, rs)
                          case Nil     => (calcReg1, Nil)
                      }
                      generateFromExpr(expr, targetReg, regs) ++ ListBuffer(
                        Move(argRegs(0), targetReg, expr.semType)
                      )
                  } else {
                      generateFromExpr(expr, argRegs(0), RegisterCtx.allCallerSavedGeneral)
                  },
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
                (if (regCtx.isCallerSavedArgsRegUsed) {
                     val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                         case r :: rs => (r, rs)
                         case Nil     => (calcReg1, Nil)
                     }
                     generateFromExpr(expr, targetReg, regs) ++ ListBuffer(
                       Move(retReg, targetReg, expr.semType)
                     )
                 } else {
                     generateFromExpr(expr, retReg, RegisterCtx.allCallerSavedGeneral)
                 })
                ++
                    regCtx.popCalleeSavedRegsInstrs ++
                    ListBuffer(
                      Move(SP, FP),
                      Dbg_CFIFrameAddress(FP, 0),
                      Pop(FP, LR),
                      Dbg_CFIRestore(LR),
                      Dbg_CFIRestore(FP),
                      Dbg_CFIFrameAddressOffset(0),
                      codegen.Return
                    ).?(extFlags.debug)
            case semantics.Exit(expr) =>
                CallWithSaveArgs(
                  if (regCtx.isCallerSavedArgsRegUsed) {
                      val (targetReg, regs) = RegisterCtx.allCallerSavedGeneral match {
                          case r :: rs => (r, rs)
                          case Nil     => (calcReg1, Nil)
                      }
                      generateFromExpr(expr, targetReg, regs) ++ ListBuffer(
                        Move(argRegs(0), targetReg, expr.semType)
                      )
                  } else {
                      generateFromExpr(expr, argRegs(0), RegisterCtx.allCallerSavedGeneral)
                  },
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
                CallWithSaveArgs(
                  generateFromExpr(expr, argRegs(0), RegisterCtx.allCallerSavedGeneral),
                  funCallInstrs
                ) // TODO
            }
            case semantics.If(cond, thenB, elseB) => ifStmtGenerate(cond, thenB, elseB)
            case semantics.While(cond, body)      => whileStmtGenerate(cond, body)
            case semantics.Block(statements)      => generateFromStmts(statements)
        })
    }

    private def exprWeight(
        expr: semantics.Expr
    )(implicit weightMap: mutable.Map[Expr, Int]): Int = {
        if (weightMap.contains(expr)) {
            weightMap(expr)
        } else {
            val weight = expr match {
                case _: (semantics.IntL | semantics.BoolL | semantics.CharL | semantics.StringL |
                        semantics.NullPair | semantics.Id) =>
                    1
                case e: semantics.UnOpApp => exprWeight(e.arg)
                case e: semantics.BinOpApp =>
                    val weight1 = exprWeight(e.arg1)
                    val weight2 = exprWeight(e.arg2)
                    if (weight1 == weight2) {
                        weight1 + 1
                    } else {
                        Math.max(weight1, weight2)
                    }
                case semantics.ArrayElem(_, exprs, _) => exprs.map(exprWeight).max + 2
            }
            weightMap(expr) = weight
            weight
        }
    }

    private def generateFromExpr(expr: semantics.Expr, targetReg: Reg, regs: List[Reg])(implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        weightMap: mutable.Map[Expr, Int] = mutable.Map()
    ): ListBuffer[Instruction] = expr match {
        case semantics.IntL(i)  => Move.moveImmediate(i, targetReg)
        case semantics.BoolL(b) => ListBuffer(Move(targetReg.toW, Imm(b)))
        case semantics.CharL(c) => ListBuffer(Move(targetReg.toW, Imm(c)))
        case semantics.StringL(v) => {
            val label = StrLabel(v)
            // Get the page bytes of the label and add the offset of the address
            ListBuffer(
              AddressPage(targetReg.toX, label),
              codegen.Add(targetReg.toX, targetReg.toX, Lower12Bits(label))
            )
        }
        case semantics.NullPair(_) => ListBuffer(Move(targetReg.toX, XZR))
        case semantics.Id(v, semType) =>
            varToMem(v) match {
                case reg: Reg => ListBuffer(Move(targetReg, reg, semType))
                case mem: Mem => LoadSafe(targetReg, mem, semType)
            }
        case arrElem: semantics.ArrayElem =>
            generateFromLValue(arrElem, targetReg, regs) ++ ListBuffer(
              Load(targetReg, Mem(targetReg), arrElem.semType)
            )
        case expr: semantics.UnOpApp  => generateFromUnOpApp(expr, targetReg, regs)
        case expr: semantics.BinOpApp => generateFromBinOpApp(expr, targetReg, regs)
    }

    private def generateFromLValue(lvalue: semantics.LValue, targetReg: Reg, regs: List[Reg])(
        implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def idGenerate(id: Id)(implicit
            varToMem: VarMemMap
        ): ListBuffer[Instruction] =
            varToMem(id.v) match {
                case Mem(reg, None) => ListBuffer(Move(targetReg.toX, reg.toX))
                case Mem(reg, Some(offset: Imm)) =>
                    AddImm(targetReg.toX, reg.toX, offset)
                case Mem(reg, Some(offset: Reg)) =>
                    ListBuffer(codegen.Add(targetReg.toX, reg.toX, offset.toX))
                case x => throw new MatchError(s"Unmatched case ${x.repr()} in idGenerate")
            }

        def arrayElemGenerate(arrayElem: ArrayElem): ListBuffer[Instruction] = {
            // Handle the case where base pointer is stored in register
            val arrBaseInstrs = varToMem(arrayElem.ref.v) match {
                case reg: Reg => ListBuffer(Move(targetReg.toX, reg.toX))
                case mem: Mem => LoadSafe(targetReg, mem, ArrayST(?))
            }

            val (indexReg, sizeReg, rs) = (targetReg, regs) match {
                case (`calcReg1`, _)     => (calcReg2, calcReg1, Nil)
                case (`calcReg2`, _)     => (calcReg1, calcReg2, Nil)
                case (_, r1 :: r2 :: rs) => (r1, r2, rs)
                case (_, r :: Nil)       => (r, calcReg1, Nil)
                case (_, Nil)            => (calcReg1, calcReg2, Nil)
            }

            // Pre: Array base pointer stored in targetReg already
            @tailrec
            def arrayElemGenerateHelper(
                acc: ListBuffer[Instruction],
                arrayElem: ArrayElem
            ): ListBuffer[Instruction] =
                (arrayElem: @unchecked) match {
                    case ArrayElem(_, Nil, elemType) =>
                        acc.dropRightInPlace(1) // Remove the last dereference
                    case a @ ArrayElem(id @ Id(v, ArrayST(elemType)), expr :: es, et) => {
                        val unfoldInstrs =
                            (if (calcRegs.contains(targetReg)) {
                                 ListBuffer(Push(targetReg)) ++
                                     generateFromExpr(expr, indexReg, Nil) ++
                                     ListBuffer(Pop(targetReg))

                             } else {
                                 generateFromExpr(
                                   expr,
                                   indexReg,
                                   if (calcRegs.contains(sizeReg)) rs else sizeReg :: rs
                                 )
                             }) ++
                                ListBuffer(
                                  Cmp(indexReg, Imm(0)),
                                  // If index < 0 bounds move index to X1 for function call
                                  CondSelect(
                                    argRegs(1),
                                    indexReg,
                                    argRegs(1),
                                    Cond.LT
                                  ),
                                  Branch(OutOfBoundsError.label, Cond.LT)
                                ) ++
                                (if (calcRegs.contains(targetReg)) {
                                     // Stack machine: pop targetReg and store the array size to targetReg, targetReg == sizeReg
                                     ListBuffer(
                                       Push(targetReg),
                                       LoadUnscaled(
                                         sizeReg.toW,
                                         Mem(targetReg, Imm(-IntST.size))
                                       )
                                     )
                                 } else {
                                     // Register machine: Seperate register so simply load the array size to sizeReg
                                     ListBuffer(
                                       LoadUnscaled(
                                         sizeReg.toW,
                                         Mem(targetReg, Imm(-IntST.size))
                                       )
                                     )
                                 }) ++ // Load array size to W8
                                ListBuffer(
                                  Cmp(indexReg.toW, sizeReg.toW),
                                  // If index >= size move index to X1 for function call
                                  CondSelect(
                                    argRegs(1),
                                    indexReg,
                                    argRegs(1),
                                    Cond.GE
                                  ),
                                  Branch(OutOfBoundsError.label, Cond.GE)
                                ) ++
                                (if (calcRegs.contains(targetReg)) {
                                     // Stack machine: overwrite sizeReg with array base pointer
                                     ListBuffer(Pop(targetReg))
                                 } else {
                                     ListBuffer.empty
                                 }) ++
                                ListBuffer(
                                  // X9 = X9 + X10 * size of type
                                  codegen.Add(
                                    targetReg,
                                    targetReg,
                                    ShiftedReg(
                                      indexReg,
                                      Shift.LSL,
                                      Imm(Integer.numberOfTrailingZeros(elemType.size))
                                    )
                                  )
                                ) ++
                                ListBuffer(
                                  Load(targetReg, Mem(targetReg))
                                ) // dereference the pointer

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
                    generateFromLValue(pairElem.arg, targetReg, regs) ++ ListBuffer(
                      Load(
                        targetReg,
                        Mem(targetReg)
                      ) // dereference the pointer to get the pair pointer
                    ) ++ pairInstrs(targetReg)
            }

        }

        (lvalue: @unchecked) match {
            case id: semantics.Id               => idGenerate(id)
            case arrayElem: semantics.ArrayElem => arrayElemGenerate(arrayElem)
            case p: PairElem                    => pairElemGenerate(p)
        }
    }

    private def generateFromRValue(rvalue: semantics.RValue, targetReg: Reg, regs: List[Reg])(
        implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx
    ): ListBuffer[Instruction] = {
        def funCallGenerate(funCall: FunCall): ListBuffer[Instruction] = {
            val FunCall(Id(id, _), exprs, semType) = funCall

            val (regParams, memParams, fpOffset) = getParamsMemory(exprs.map(_.semType))

            val (regExprs, memExprs) = exprs.splitAt(regParams.size)

            val fpSpOffset = FP.size + LR.size
            val spOffset = fpOffset - fpSpOffset

            CallWithSaveArgs(
              SubImm(SP, SP, Imm(spOffset)) ++
                  regExprs.zip(regParams).flatMap(generateFromExpr(_, _, regs)) ++
                  memParams
                      .map {
                          case Mem(FP, Some(Imm(offset))) => Mem(SP, Imm(offset - fpSpOffset))
                          case _ => throw new MatchError("Unmatched case in funCallGenerate")
                      }
                      .zip(memExprs)
                      .flatMap { case (mem, expr) =>
                          generateFromExpr(expr, targetReg, regs) ++ StoreSafe(
                            targetReg,
                            mem,
                            expr.semType
                          )
                      },
              ListBuffer(Call(LocalLabel(id)))
            ) ++ ListBuffer(Move(targetReg, ip0, funCall.semType))
        }

        def pairElemGenerate(pairElem: PairElem): ListBuffer[Instruction] =
            // Evaluate the pointer of pairelem to targetReg
            generateFromLValue(pairElem, targetReg, regs) ++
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

            val (r, rs) = regs match {
                case r :: rs => (r, rs)
                case Nil     => (calcReg1, Nil)
            }

            // Pre: Array base pointer already stored in ip0
            def storeExprToMem(expr: Expr): ListBuffer[Instruction] =
                generateFromExpr(expr, r, rs) ++
                    ListBuffer(
                      Store(r, Mem(ip0), expr.semType), // Store expr to array
                      codegen.Add(ip0, ip0, Imm(elemT.size)) // Increment by elemT size
                    )

            CallWithSaveArgs(
              // 4 bytes for size + array length * elem size
              Move.moveImmediate(IntST.size + exprs.size * elemT.size, argRegs(0)),
              ListBuffer(Call(Malloc.label))
            ) ++
                Move.moveImmediate(exprs.size, r) ++
                ListBuffer(
                  Store(r.toW, Mem(ip0)), // Store the length to the first 4 bytes
                  codegen.Add(ip0, ip0, Imm(IntST.size)),
                  if (calcRegs.contains(targetReg)) Push(ip0)
                  else Move(targetReg.toX, ip0.toX) // Move array base pointer to temp reg
                ) ++
                exprs.flatMap(storeExprToMem) ++
                (if (calcRegs.contains(targetReg)) ListBuffer(Pop(targetReg)) else ListBuffer.empty)
        }

        def arraySLGenerate(literal: ArraySL): ListBuffer[Instruction] = {
            val ArraySL(expr, ArrayST(elemT)) = literal: @unchecked

            val (reg, rs) = (targetReg, regs) match {
                case (`calcReg1`, _) => (calcReg2, Nil)
                case (`calcReg2`, _) => (calcReg1, Nil)
                case (_, r :: rs)    => (r, rs)
                case (_, Nil)        => (calcReg1, Nil)
            }

            generateFromExpr(expr, reg, rs) ++
                ListBuffer(Push(reg)) ++ // Store the size of the array
                CallWithSaveArgs(
                  ListBuffer(Move(argRegs(0).toW, reg.toW), Move(reg.toW, Imm(elemT.size))) ++
                      MulWithOverFlow(
                        argRegs(0).toW,
                        argRegs(0).toW,
                        reg.toW
                      ) ++
                      AddWithOverFlow(
                        argRegs(0).toW,
                        argRegs(0).toW,
                        Imm(IntST.size)
                      ),
                  ListBuffer(Call(Malloc.label))
                ) ++ ListBuffer(
                  Move(targetReg.toX, ip0.toX), // Store the array base pointer in targetReg
                  Pop(reg), // get the calculated size back
                  Store(reg.toW, Mem(targetReg)), // Store the length to the first 4 bytes
                  codegen.Add(targetReg.toX, targetReg.toX, Imm(IntST.size))
                )
        }

        def pairLiteralGenerate(literal: PairL): ListBuffer[Instruction] = {
            // Pre: Memory location of pair already stored in ip0
            def storeExprToMem(expr: Expr, isFst: Boolean): ListBuffer[Instruction] =
                generateFromExpr(expr, targetReg, regs) ++ ListBuffer(
                  Store(targetReg, Mem(ip0, Imm(if (isFst) 0 else 8)))
                )

            CallWithSaveArgs(
              ListBuffer(Move(argRegs(0).toX, Imm(PairST(?, ?).size))),
              ListBuffer(Call(Malloc.label))
            ) ++
                storeExprToMem(literal.firstV, true) ++
                storeExprToMem(literal.secondV, false) ++
                ListBuffer(
                  // Store the pair pointer to return register
                  Move(targetReg.toX, ip0.toX)
                )
        }

        rvalue match {
            case e: Expr              => generateFromExpr(e, targetReg, regs)
            case f: semantics.FunCall => funCallGenerate(f)
            case p: PairElem          => pairElemGenerate(p)
            case a: semantics.ArrayL  => arrayLiteralGenerate(a)
            case s: semantics.ArraySL => arraySLGenerate(s)
            case p: semantics.PairL   => pairLiteralGenerate(p)
        }
    }

    private def generateFromBinOpApp(binOp: semantics.BinOpApp, targetReg: Reg, regs: List[Reg])(
        implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        weightMap: mutable.Map[Expr, Int]
    ): ListBuffer[Instruction] = {
        def generate(
            binOpInstrs: (Reg, Reg, Reg) => ListBuffer[Instruction]
        ): ListBuffer[Instruction] = {
            (targetReg, regs) match {
                case (reg, _) if (calcRegs.contains(reg)) =>
                    generateFromExpr(binOp.arg1, calcReg1, regs) ++
                        ListBuffer(Push(calcReg1)) ++
                        generateFromExpr(binOp.arg2, calcReg2, regs) ++
                        ListBuffer(Pop(calcReg1)) ++
                        binOpInstrs(targetReg, calcReg1, calcReg2)
                case (_, r :: rs) =>
                    (if (exprWeight(binOp.arg1) >= exprWeight(binOp.arg2)) {
                         generateFromExpr(binOp.arg1, targetReg, regs) ++
                             generateFromExpr(binOp.arg2, r, rs)
                     } else {
                         generateFromExpr(binOp.arg2, r, targetReg :: rs) ++
                             generateFromExpr(binOp.arg1, targetReg, rs)
                     }) ++
                        binOpInstrs(targetReg, targetReg, r)
                case (_, Nil) =>
                    generateFromExpr(binOp.arg1, targetReg, Nil) ++
                        generateFromExpr(binOp.arg2, calcReg1, Nil) ++
                        binOpInstrs(targetReg, targetReg, calcReg1)
            }
        }

        def cmpFlagsToRegVal(cond: Cond, dest: Reg, r1: Reg, r2: Reg): ListBuffer[Instruction] =
            ListBuffer(
              Cmp(r1, r2),
              Cset(dest.toW, cond)
            )

        // X9 := arg1, X10 := arg2, res := X9
        val binOpInstrs = (dest: Reg, r1: Reg, r2: Reg) =>
            binOp match {
                case _: semantics.Mul => MulWithOverFlow(dest.toW, r1.toW, r2.toW)
                case _: semantics.Div => DivWithZeroErr(dest.toW, r1.toW, r2.toW)
                case _: semantics.Mod => ModWithZeroErr(dest.toW, r1.toW, r2.toW)
                case _: semantics.Add => AddWithOverFlow(dest.toW, r1.toW, r2.toW)
                case _: semantics.Sub => SubWithOverFlow(dest.toW, r1.toW, r2.toW)
                case _: semantics.Gt  => cmpFlagsToRegVal(Cond.GT, dest.toW, r1.toW, r2.toW)
                case _: semantics.Geq => cmpFlagsToRegVal(Cond.GE, dest.toW, r1.toW, r2.toW)
                case _: semantics.Lt  => cmpFlagsToRegVal(Cond.LT, dest.toW, r1.toW, r2.toW)
                case _: semantics.Leq => cmpFlagsToRegVal(Cond.LE, dest.toW, r1.toW, r2.toW)
                case _: semantics.Eq =>
                    cmpFlagsToRegVal(
                      Cond.EQ,
                      dest,
                      binOp.arg1.semType.regMode(r1),
                      binOp.arg2.semType.regMode(r2)
                    )
                case _: semantics.Neq =>
                    cmpFlagsToRegVal(
                      Cond.NE,
                      dest,
                      binOp.arg1.semType.regMode(r1),
                      binOp.arg2.semType.regMode(r2)
                    )
                case _: semantics.And =>
                    ListBuffer(codegen.And(dest.toW, r1.toW, r2.toW))
                case _: semantics.Or =>
                    ListBuffer(codegen.Orr(dest.toW, r1.toW, r2.toW))
            }

        generate(binOpInstrs)
    }

    private def generateFromUnOpApp(unOp: semantics.UnOpApp, targetReg: Reg, regs: List[Reg])(
        implicit
        varToMem: VarMemMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        weightMap: mutable.Map[Expr, Int]
    ): ListBuffer[Instruction] = {
        val argInstrs = generateFromExpr(unOp.arg, targetReg, regs)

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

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

val optimise_arg: Boolean = false

object CodeGenerator {
    type VarMemMap = mutable.Map[String, RegOrMem]
    type ConstExprMap = mutable.Map[String, Expr]
    type PredefinedFuns = mutable.Set[PredefinedFun]

    def generateAssembly(ast: Program): List[Instruction] = {
        implicit val strLabelCtx: StringLabelCtx = StringLabelCtx()
        implicit val predefinedFuns: PredefinedFuns = mutable.Set()
        implicit val branchCtx: BranchCtx = BranchCtx(GlobalLabel.main)
        implicit val optimise: Boolean = optimise_arg

        implicit val constExprMap: ConstExprMap = mutable.Map()

        var newAst = ast

        if (optimise) {
            genConstExprMap(ast)
            newAst = substituteConsts(ast)
        }

        val funAsm = newAst.fs.flatMap(generateFromFun)

        implicit val regCtx: RegisterCtx = RegisterCtx()
        implicit val varToMem: VarMemMap = mutable.Map()
        implicit val functionCtx: FunctionCtx = FunctionCtx()
        val offset: Int = mapVarToMem(newAst.main)

        val prologue = ListBuffer(
          Text,
          Global(GlobalLabel.main),
          DefLabel(GlobalLabel.main),
          Push(FP, LR),
          Move(FP, SP),
          codegen.Sub(SP, SP, Imm(offset)) // Allocate stack space for local variables
        )

        val epilogue = ListBuffer(
          Move(retReg, Imm(0)),
          Move(SP, FP),
          Pop(FP, LR),
          codegen.Return
        )

        val mainAsm = generateFromStmts(newAst.main)

        val predefinedAsm = ListBuffer.from(predefinedFuns).flatMap(_.instructions)

        (ListBuffer(Data) ++ strLabelCtx
            .generateLiterals() ++ prologue ++ mainAsm ++ epilogue ++ funAsm ++ predefinedAsm).toList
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

        def constMapFunBody(f: Fun): Unit = f match {
            case Fun(_, _, _, b) => constMapStmts(b)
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

        def constRepFunBody(f: Fun): Fun = f match {
            case Fun(rt, id, ps, b) => Fun(rt, id, ps, constRepStmts(b))(f.pos)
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

    private def generateFromFun(fun: Fun)(implicit
        constExprMap: ConstExprMap,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        optimise: Boolean
    ): ListBuffer[Instruction] = {
        val Fun(_, Id(name, _), params, body) = fun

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

        ListBuffer(DefLabel(LocalLabel(name))) ++
            ListBuffer(
              Push(FP, LR),
              Move(FP, SP)
            ) ++
            SubImm(SP, SP, Imm(spOffset)) ++ // Byte allign SP
            generateFromStmts(body)
    }

    private def generateFromStmts(stmts: semantics.Stmts)(implicit
        varToMem: VarMemMap,
        constExprMap: ConstExprMap,
        regCtx: RegisterCtx,
        strLabelCtx: StringLabelCtx,
        predefinedFuns: PredefinedFuns,
        branchCtx: BranchCtx,
        functionCtx: FunctionCtx,
        optimise: Boolean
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
        functionCtx: FunctionCtx,
        optimise: Boolean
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

        def ifStmtGenerate(cond: Expr, thenB: Stmts, elseB: Stmts)(implicit
            optimise: Boolean
        ): ListBuffer[Instruction] =
            if (optimise) {
                maybeConstCond(cond) match {
                    case Some(true)  => generateFromStmts(thenB)
                    case Some(false) => generateFromStmts(elseB)
                    case None        => ifStmtGenerateRegular(cond, thenB, elseB)
                }
            } else {
                ifStmtGenerateRegular(cond, thenB, elseB)
            }

        def ifStmtGenerateRegular(cond: Expr, thenB: Stmts, elseB: Stmts)(implicit
            optimise: Boolean
        ): ListBuffer[Instruction] = {
            val elseBranch = BranchLabel()
            val condBranch = BranchLabel()
            return generateFromExpr(cond, calcReg1) ++ ListBuffer(
              Cmp(XZR, calcReg1),
              Branch(elseBranch, Cond.EQ)
            )
                ++ generateFromStmts(thenB) ++ ListBuffer(
                  Branch(condBranch),
                  DefLabel(elseBranch)
                )
                ++ generateFromStmts(elseB) ++ ListBuffer(DefLabel(condBranch))
        }

        def whileStmtGenerate(cond: Expr, body: Stmts): ListBuffer[Instruction] =
            if (maybeConstCond(cond) == Some(false) && optimise) {
                ListBuffer()
            } else {
                whileStmtGenerateRegular(cond, body)
            }

        def whileStmtGenerateRegular(cond: Expr, body: Stmts): ListBuffer[Instruction] = {
            val whileBranch = BranchLabel()
            val condBranch = BranchLabel()

            ListBuffer(Branch(condBranch), DefLabel(whileBranch)) ++ generateFromStmts(body)
                ++ ListBuffer(DefLabel(condBranch)) ++ generateFromExpr(cond, calcReg1)
                ++ ListBuffer(Cmp(calcReg1, Imm(true)), Branch(whileBranch, Cond.EQ))
        }

        stmt match {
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
                    ListBuffer(Move(SP, FP), Pop(FP, LR), codegen.Return)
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
        }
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

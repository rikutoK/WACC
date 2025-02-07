package wacc.semantics

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import wacc.{syntax}
import wacc.syntax.{
    SynType,
    IntT,
    BoolT,
    CharT,
    StringT,
    ArrayT,
    PairT,
    PairElemType,
    ErasedPairT,
    Program,
    Fun,
    Expr,
    Id,
    Stmt,
    Parameter,
    Skip,
    VarDeclaration,
    Assign,
    Read,
    Free,
    Return,
    Block,
    ArrayL,
    PairL,
    Exit,
    Print,
    While,
    If,
    ArrayElem,
    FstPairElem,
    SndPairElem,
    FunCall,
    Not,
    Neg,
    Len,
    Ord,
    Chr,
    Mul,
    Div,
    Mod,
    Add,
    Sub,
    Gt,
    Geq,
    Lt,
    Leq,
    Eq,
    Neq,
    And,
    Or
}
import wacc.syntax.QualifiedName
import wacc.VanillaError
import wacc.LineErrorInfo

type SymbolTable = Map[String, (SemType, String)]
type MutableSymbolTable = mutable.Map[String, (SemType, String)]
type FunctionTable = Map[String, (SemType, List[SemType])]
type MutableFunctionTable = mutable.Map[String, (SemType, List[SemType])]

object SemanticsAnalyzer {
    // TODO temporal semantic error
    val dummyError = SemanticError(
      (8, 8),
      None,
      VanillaError(
        None,
        Set(),
        Set(),
        LineErrorInfo("Dummy Error", Seq("Line 1", "Line 2"), Seq("Line 4", "Line 5"), 0, 1, 20)
      )
    )

    extension (synType: SynType) {
        private def toSemType(pairElemType: PairElemType): SemType =
            pairElemType match {
                case pt: ErasedPairT        => PairST(?, ?)
                case pt: IntT               => IntST
                case pt: BoolT              => BoolST
                case pt: CharT              => CharST
                case pt: StringT            => StringST
                case ArrayT(elemT: SynType) => ArrayST(elemT.toSemType())
            }

        private def toSemType(): SemType =
            synType match {
                case synType: IntT          => IntST
                case synType: BoolT         => BoolST
                case synType: CharT         => CharST
                case synType: StringT       => StringST
                case ArrayT(elemT)          => ArrayST(elemT.toSemType())
                case PairT(firstT, secondT) => PairST(toSemType(firstT), toSemType(secondT))
            }
    }

    extension (counter: mutable.Map[String, Int]) {
        private def getAndInc(name: String): Int = {
            val n = counter.getOrElse(name, 0)
            counter(name) = n + 1
            n
        }
    }

    private def uniqueName(name: String, n: Int): String = s"$name-$n"

    def rename(ast: syntax.Program)(implicit
        symbolTable: MutableSymbolTable,
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError]
    ): syntax.Program = {
        implicit val counter: mutable.Map[String, Int] = mutable.Map()

        val syntax.Program(fs, main) = ast

        val currentScope: mutable.Map[String, String] = mutable.Map()
        val parentScope: Map[String, String] = Map()

        syntax.Program(fs.map(renameFun), main.map(renameStmt(_, currentScope, parentScope)))(
          ast.pos
        )
    }

    private def renameFun(fun: syntax.Fun)(implicit
        symbolTable: MutableSymbolTable,
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.Fun = {
        val Fun(retT, id @ Id(name: String), params, body) = fun

        if (functionTable.contains(name)) {
            errors += dummyError // TODO
        } else {
            functionTable(name) = (retT.toSemType(), params.map(_.paramType.toSemType()))
        }

        val currentScope = mutable.Map[String, String]()
        val parentScope = Map[String, String]()

        Fun(
          retT,
          Id(QualifiedName(name))(id.pos),
          params.map { case param @ Parameter(paramType, id) =>
              Parameter(paramType, renameId(id, currentScope, parentScope))(param.pos)
          },
          body.map(renameStmt(_, currentScope, parentScope))
        )(fun.pos)
    }

    private def renameId(
        id: syntax.Id,
        currentScope: mutable.Map[String, String],
        parentScope: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.Id = {
        val Id(name: String) = (id: @unchecked)

        if (currentScope.contains(name)) {
            Id(QualifiedName(currentScope(name)))(id.pos)
        } else if (parentScope.contains(name)) {
            Id(QualifiedName(parentScope(name)))(id.pos)
        } else {
            val n = counter.getAndInc(name)
            val newName = uniqueName(name, n)
            symbolTable(newName) = (?, name)
            errors += dummyError // TODO
            Id(QualifiedName(newName))(id.pos)
        }
    }

    private def renameStmt(
        stmt: syntax.Stmt,
        currentScope: mutable.Map[String, String],
        parentScope: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.Stmt = {
        val renamedStmt: ((Int, Int)) => syntax.Stmt = (stmt: @unchecked) match {
            case VarDeclaration(varType, id @ Id(name: String), rval) =>
                val n = counter.getAndInc(name)
                val newName = uniqueName(name, n)
                symbolTable(newName) = (varType.toSemType(), name)

                if (currentScope.contains(name)) {
                    errors += dummyError // TODO
                } else {
                    currentScope(name) = newName
                }

                VarDeclaration(
                  varType,
                  Id(QualifiedName(newName))(id.pos),
                  renameRvalue(rval, currentScope, parentScope)
                )
            case Assign(lval, rval) =>
                Assign(
                  renameLValue(lval, currentScope, parentScope),
                  renameRvalue(rval, currentScope, parentScope)
                )
            case Read(lval) =>
                Read(renameLValue(lval, currentScope, parentScope))
            case Free(expr) =>
                Free(renameExpr(expr, currentScope, parentScope))
            case Return(expr) =>
                Return(renameExpr(expr, currentScope, parentScope))
            case Exit(expr) =>
                Exit(renameExpr(expr, currentScope, parentScope))
            case Print(ln, expr) =>
                Print(ln, renameExpr(expr, currentScope, parentScope))
            case If(cond, thenB, elseB) =>
                val thenBScope: mutable.Map[String, String] = mutable.Map()
                val elseBScope: mutable.Map[String, String] = mutable.Map()
                val newParentScope: Map[String, String] = parentScope ++ currentScope
                If(
                  renameExpr(cond, currentScope, parentScope),
                  thenB.map(renameStmt(_, thenBScope, newParentScope)),
                  elseB.map(renameStmt(_, elseBScope, newParentScope))
                )
            case While(cond, body) =>
                val bodyScope: mutable.Map[String, String] = mutable.Map()
                val newParentScope: Map[String, String] = parentScope ++ currentScope
                While(
                  renameExpr(cond, currentScope, parentScope),
                  body.map(renameStmt(_, bodyScope, newParentScope))
                )
            case Block(stmts) =>
                val newCurrentScope: mutable.Map[String, String] = mutable.Map()
                val newParentScope: Map[String, String] = parentScope ++ currentScope
                Block(stmts.map(renameStmt(_, newCurrentScope, newParentScope)))
            case stmt: syntax.Skip => Skip()
        }

        renamedStmt(stmt.pos)
    }

    private def renameLValue(
        lval: syntax.LValue,
        currentScope: mutable.Map[String, String],
        parentScope: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.LValue = {
        lval match {
            case FstPairElem(arg) =>
                FstPairElem(renameLValue(arg, currentScope, parentScope))(lval.pos)
            case SndPairElem(arg) =>
                SndPairElem(renameLValue(arg, currentScope, parentScope))(lval.pos)
            case ArrayElem(id, indices) =>
                ArrayElem(
                  renameId(id, currentScope, parentScope),
                  indices.map(renameExpr(_, currentScope, parentScope))
                )(lval.pos)
            case id: Id => renameId(id, currentScope, parentScope)
        }
    }

    private def renameRvalue(
        rval: syntax.RValue,
        currentScope: mutable.Map[String, String],
        parentScope: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.RValue = {
        rval match {
            case expr: Expr => renameExpr(expr, currentScope, parentScope)
            case FunCall(id, args) =>
                FunCall(
                  renameId(id, currentScope, parentScope),
                  args.map(renameExpr(_, currentScope, parentScope))
                )(rval.pos)
            case FstPairElem(arg) =>
                FstPairElem(renameLValue(arg, currentScope, parentScope))(rval.pos)
            case SndPairElem(arg) =>
                SndPairElem(renameLValue(arg, currentScope, parentScope))(rval.pos)
            case ArrayL(exprs) =>
                ArrayL(exprs.map(renameExpr(_, currentScope, parentScope)))(rval.pos)
            case PairL(fst, snd) =>
                PairL(
                  renameExpr(fst, currentScope, parentScope),
                  renameExpr(snd, currentScope, parentScope)
                )(rval.pos)
        }
    }

    private def renameExpr(
        expr: syntax.Expr,
        cs: mutable.Map[String, String],
        ps: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.Expr = {
        expr match {
            case e: Id       => renameId(e, cs, ps)
            case Not(e)      => Not(renameExpr(e, cs, ps))(expr.pos)
            case Neg(e)      => Neg(renameExpr(e, cs, ps))(expr.pos)
            case Len(e)      => Len(renameExpr(e, cs, ps))(expr.pos)
            case Ord(e)      => Ord(renameExpr(e, cs, ps))(expr.pos)
            case Chr(e)      => Chr(renameExpr(e, cs, ps))(expr.pos)
            case Mul(e1, e2) => Mul(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Div(e1, e2) => Div(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Mod(e1, e2) => Mod(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Add(e1, e2) => Add(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Sub(e1, e2) => Sub(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Gt(e1, e2)  => Gt(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Geq(e1, e2) => Geq(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Lt(e1, e2)  => Lt(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Leq(e1, e2) => Leq(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Eq(e1, e2)  => Eq(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Neq(e1, e2) => Neq(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case And(e1, e2) => And(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case Or(e1, e2)  => Or(renameExpr(e1, cs, ps), renameExpr(e2, cs, ps))(expr.pos)
            case expr        => expr
        }
    }

    def typeCheck(
        ast: syntax.Program
    )(implicit
        symbolTable: MutableSymbolTable,
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError]
    ): Program = {
        // val symTable = mutable.Map(_symTable.toSeq: _*)

        //     def checkExpr(
        //         expr: Expr,
        //         symbolTable: MutableSymbolTable
        //     ): (Expr, SemType, List[SemanticError]) =
        //         expr match {
        //             case IntL(v, _)                => (expr, IntST, Nil)
        //             case BoolL(v, _)               => (expr, BoolST, Nil)
        //             case CharL(v, _)               => (expr, CharST, Nil)
        //             case StringL(v, _)             => (expr, StringST, Nil)
        //             case ArrayL(vs, _)             => ???
        //             case PairL(firstV, secondV, _) => ???
        //             case FunCall(fName, args, _)   => ???
        //             case ArrayElem(name, index, _) => ???
        //             case Id(v, _) =>
        //                 symbolTable.get(v) match {
        //                     case Some(entry) =>
        //                         entry match {
        //                             case (t: SemType, _) => (expr, t, Nil)
        //                             case (_, _) =>
        //                                 (
        //                                   expr,
        //                                   ?,
        //                                   List(UndefinedNameError((0, 0)))
        //                                 ) // should be unreachable.
        //                         }
        //                     case None =>
        //                         (
        //                           expr,
        //                           ?,
        //                           List(UndefinedNameError((0, 0)))
        //                         ) // variable name was not found in the symbol table.
        //                 }

        //             case binOpApp: BinOpApp =>
        //                 val (e1, t1, err1) = checkExpr(binOpApp.arg1, symbolTable)
        //                 val (e2, t2, err2) = checkExpr(binOpApp.arg2, symbolTable)
        //                 sameType(t1, t2) match {
        //                     case true => (expr, t1, err1 ++ err2)
        //                     case _ =>
        //                         (
        //                           expr,
        //                           t1,
        //                           err1 ++ err2 :+ TypeMismatchError(t1, t2, (0, 0))
        //                         ) // unmatching types for binary operation.
        //                 }
        //             case unOpApp: UnOpApp =>
        //                 val (e, t, err) = checkExpr(unOpApp.arg, symbolTable)
        //                 (expr, t, Nil)
        //             case _ =>
        //                 (
        //                   expr,
        //                   MissingST,
        //                   List(UndefinedNameError((0, 0)))
        //                 ) // no matching types were found. TODO: change the error type.
        //         }

        //     def checkStmt(
        //         stmt: Stmt,
        //         symbolTable: MutableSymbolTable
        //     ): (Stmt, List[SemanticError]) = stmt match {
        //         case VarDeclaration(varType: Type, name: String, value: Expr) =>
        //             println("VarDeclaration")
        //             val (v, vType, errs) = checkExpr(value, symbolTable)
        //             vType match {
        //                 case MissingST =>
        //                     symbolTable ++ name -> varType
        //                     (VarDeclaration(varType, name, v)(value.pos), errs) // type inference?
        //                 case PairST  => ???
        //                 case ArrayST => ??? // type inferences?
        //                 case _ if vType == varType =>
        //                     println("- Type Match")
        //                     (VarDeclaration(varType, name, v)(value.pos), errs)
        //                 case _ =>
        //                     println("- Type Mismatch")
        //                     (
        //                       VarDeclaration(varType, name, v)(value.pos),
        //                       errs :+ TypeMismatchError(varType, vType, value.pos)
        //                     )
        //             }
        //         case Assign(targ: Expr, value: Expr) =>
        //             println("Assign")
        //             val (target, targetType, err1) = checkExpr(targ, symbolTable)
        //             val (valExpr, valueType, err2) = checkExpr(value, symbolTable)
        //             valueType match {
        //                 case _ if valueType == targetType =>
        //                     println("- Type Match")
        //                     (Assign(target, valExpr)(targ.pos), err1 ++ err2)
        //                 case _ =>
        //                     println("- Type Mismatch")
        //                     (
        //                       Assign(target, valExpr)(targ.pos),
        //                       err1 ++ err2 :+ TypeMismatchError(targetType, valueType, targ.pos)
        //                     )
        //             }
        // case Return(expr) =>
        //     val (e, t, errors) = checkExpr(expr, symbolTable)
        //     // For now, just return the type of the expression as return type
        //     (Return(e)(e.pos), symbolTable, errors)
        // case If(cond, thenB, elseB) =>
        //     val (condition, condType, errors1) = checkExpr(cond, symbolTable)
        //     if (condType != BoolT) {
        //         val error = TypeError(BoolT, condType, cond.pos)
        //         (If(condition, thenB, elseB)(cond.pos), symbolTable, errors1 :+ error)
        //     } else {
        //         val (thenBlock, sym1, errors2) = checkStmt(thenB, symbolTable)
        //         val (elseBlock, sym2, errors3) = checkStmt(elseB, sym1)
        //         (
        //           If(condition, thenBlock, elseBlock)(cond.pos),
        //           sym2,
        //           errors1 ++ errors2 ++ errors3
        //         )
        //     }
        // // Add cases for other statements like While, Print, etc.
        //     case Block(statements: List[Stmt]) =>
        //         println("Block")
        //         val (updatedStmts, errors) =
        //             statements.foldLeft((List[Stmt](), List[SemanticError]())) {
        //                 case ((accStmts, accErrors), stmt) =>
        //                     val (updatedStmt, newErrors) =
        //                         checkStmt(stmt, symbolTable)
        //                     println(s"Error: $newErrors")
        //                     (accStmts :+ updatedStmt, accErrors ++ newErrors)
        //             }
        //         (Block(updatedStmts)(statements.head.pos), errors)
        //     case _ => (stmt, Nil)
        // }

        // val (functions, funcErrors) =
        //     ast.fs.foldLeft((List.empty[Fun], List[SemanticError]())) { case ((accFuncs, accErrors), fun) =>
        //         val (funStmt, funErrors) = checkStmt(fun.body, symTable)
        //         (
        //           accFuncs :+ fun.copy(body = funStmt)(fun.pos),
        //           accErrors ++ funErrors
        //         )
        //     }

        // val (mainStmt, errors) = checkStmt(ast.main, symTable)
        ???
        // (Program(functions, mainStmt)((0, 0)), symTable, funcErrors ++ errors)
    }

    def analyze(ast: Program): (Program, List[SemanticError]) = {
        implicit val symTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val flattenedAst: syntax.Program = rename(ast)
        val typeCheckedAst: Program = typeCheck(flattenedAst)

        (typeCheckedAst, errors.toList)
    }
}

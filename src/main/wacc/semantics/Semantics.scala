package wacc.semantics

import scala.collection.mutable
import wacc.{Error, SemanticError}

type SymbolTable = Map[String, (SemType, String)]
type MutableSymbolTable = mutable.Map[String, (SemType, String)]

object SemanticsAnalyzer {
    def rename(ast: Program): (Program, MutableSymbolTable, List[SemanticError]) = {
        val symTable: MutableSymbolTable = mutable.Map()
        val counter: mutable.Map[String, Int] = mutable.Map()
        val parentScope: Map[String, String] = Map()

        val Program(fs, main) = ast

        val renamedFuns: (List[Fun], List[SemanticError]) =
            fs.foldLeft((List.empty[Fun], List.empty[SemanticError])) {
                case ((funs, errors), fun) =>
                    rename(fun, symTable, counter, parentScope, mutable.Map()) match {
                        case (newFuns, newErrors) =>
                            (funs ++ List(newFuns), errors ++ newErrors)
                    }
            }
        val renamedMain: (Stmts, List[SemanticError]) =
            rename(main, symTable, counter, parentScope, mutable.Map())

        val (funList, err1) = renamedFuns
        val (stmt, err2) = renamedMain

        (Program(funList, stmt)((0, 0)), symTable, err1 ++ err2)
    }

    private def rename[T](
        node: T,
        symTable: MutableSymbolTable,
        counter: mutable.Map[String, Int],
        parentScope: Map[String, String],
        curScope: mutable.Map[String, String]
    ): (T, List[SemanticError]) = {
        node match {
            case Parameter(paramType, name)  =>
            case f @ Fun(_, _, params, body) => ???
            case b @ Block(stmts)            => ???
        }

        ???
    }

    def typeCheck(
        ast: Program,
        symTable: MutableSymbolTable
    ): (Program, MutableSymbolTable, List[SemanticError]) = {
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
        val (flattenedAst, symTable, errors1) = rename(ast)
        val (typeCheckedAst, _, errors) = typeCheck(flattenedAst, symTable)
        (typeCheckedAst, errors)
    }
}

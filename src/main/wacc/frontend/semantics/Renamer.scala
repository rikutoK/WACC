package wacc.frontend.semantics

import scala.collection.mutable
import scala.collection.mutable.ListBuffer

import wacc.ErrorRaw
import wacc.frontend.{syntax}
import wacc.frontend.syntax.*

type SymbolTable = Map[String, (SemType, String)]
type MutableSymbolTable = mutable.Map[String, (SemType, String)]
type FunctionTable = Map[String, (SemType, List[SemType])]
type MutableFunctionTable = mutable.Map[String, (SemType, List[SemType])]

object Renamer {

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

        val syntax.Program(imports, fs, main) = ast

        fs.map {
            case fun @ syntax.Fun(isPublic, retT, id @ Id(name: String), params, _) =>
                val pos = fun.pos
                if (functionTable.contains(name)) {
                    errors += SemanticError(
                      pos,
                      None,
                      Set(),
                      Set("function name already declared")
                    )
                } else {
                    functionTable(name) = (retT.toSemType(), params.map(_.paramType.toSemType()))
                }
            case fun @ syntax.ExternalFun(retT, id @ Id(name: String), params, body) =>
                val pos = fun.pos
                if (functionTable.contains(name)) {
                    errors += SemanticError(
                      pos,
                      None,
                      Set(),
                      Set("function name already declared")
                    )
                } else {
                    functionTable(name) = (retT.toSemType(), params.map(_.paramType.toSemType()))
                }
            case _ => // unchecked
        }

        val currentScope: mutable.Map[String, String] = mutable.Map()
        val parentScope: Map[String, String] = Map()

        syntax.Program(
          imports,
          fs.map(renameFun),
          main.map(renameStmt(_, currentScope, parentScope))
        )(
          ast.pos
        )
    }

    private def renameFun(fun: syntax.GeneralFun)(implicit
        symbolTable: MutableSymbolTable,
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.GeneralFun = {
        val currentScope = mutable.Map[String, String]()
        val parentScope = Map[String, String]()
        var pos = (0, 0)

        val (isPublic, retT, id @ Id(name: String), params, body, isLocal) = fun match {
            case func @ syntax.Fun(a, b, c, d, e) =>
                pos = func.pos
                (a, b, c, d, e, true): @unchecked
            case func @ syntax.ExternalFun(a, b, c, e) =>
                pos = func.pos
                (false, a, b, c, e, false): @unchecked
        }: @unchecked

        val newParams = params.map(param =>
            val syntax.Parameter(paramType, id @ Id(name: String)) = param: @unchecked
            val n = counter.getAndInc(name)
            val newName = uniqueName(name, n)
            symbolTable(newName) = (paramType.toSemType(), name)

            if (currentScope.contains(name)) {
                errors += SemanticError(
                  (0, 0),
                  None,
                  Set(),
                  Set(s"variable $name redeclared")
                )

            } else {
                currentScope(name) = newName
            }
            syntax.Parameter(paramType, Id(QualifiedName(newName))(id.pos))(param.pos)
        )

        val newCurrentScope: mutable.Map[String, String] = mutable.Map()
        val newParentScope: Map[String, String] = parentScope ++ currentScope

        if (isLocal) {
            syntax.Fun(
              isPublic,
              retT,
              Id(QualifiedName(name))(id.pos),
              newParams,
              body.map(renameStmt(_, newCurrentScope, newParentScope))
            )(pos)
        } else {
            syntax.ExternalFun(
              retT,
              Id(QualifiedName(name))(id.pos),
              newParams,
              body.map(renameStmt(_, newCurrentScope, newParentScope))
            )(pos)
        }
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
            errors += SemanticError(
              id.pos,
              None,
              Set(),
              Set(s"variable $name is undeclared")
            )
            Id(QualifiedName(newName))(id.pos)
        }
    }

    private def renameStmt(
        stmt: syntax.Stmt,
        currentScope: mutable.Map[String, String],
        parentScope: Map[String, String]
    )(implicit
        symbolTable: MutableSymbolTable,
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.Stmt = {
        val renamedStmt: ((Int, Int)) => syntax.Stmt = (stmt: @unchecked) match {
            case VarDeclaration(varType, id @ Id(name: String), rval) =>
                val n = counter.getAndInc(name)
                val newName = uniqueName(name, n)
                symbolTable(newName) = (varType.toSemType(), name)

                if (currentScope.contains(name)) {
                    errors += SemanticError(
                      id.pos,
                      None,
                      Set(),
                      Set(s"variable $name redeclared")
                    )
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
        functionTable: MutableFunctionTable,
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
        functionTable: MutableFunctionTable,
        errors: ListBuffer[SemanticError],
        counter: mutable.Map[String, Int]
    ): syntax.RValue = {
        (rval: @unchecked) match {
            case expr: Expr => renameExpr(expr, currentScope, parentScope)
            case FunCall(id @ Id(name: String), args) =>
                if (functionTable.contains(name)) then
                    FunCall(
                      Id(QualifiedName(name))(id.pos),
                      args.map(renameExpr(_, currentScope, parentScope))
                    )(rval.pos)
                else
                    errors += SemanticError(
                      rval.pos,
                      Some(ErrorRaw("function invocation")),
                      Set(
                        ErrorRaw("previously defined function id")
                      ),
                      Set("invoking undeclared function")
                    )
                    functionTable(name) = (?, List())
                    FunCall(
                      Id(QualifiedName(name))(id.pos),
                      args.map(renameExpr(_, currentScope, parentScope))
                    )(rval.pos)
            case FstPairElem(arg) =>
                FstPairElem(renameLValue(arg, currentScope, parentScope))(rval.pos)
            case SndPairElem(arg) =>
                SndPairElem(renameLValue(arg, currentScope, parentScope))(rval.pos)
            case ArrayL(exprs) =>
                ArrayL(exprs.map(renameExpr(_, currentScope, parentScope)))(rval.pos)
            case ArraySL(expr) =>
                ArraySL(renameExpr(expr, currentScope, parentScope))(rval.pos)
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
        functionTable: MutableFunctionTable,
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
            case ArrayElem(id, indices) =>
                ArrayElem(renameId(id, cs, ps), indices.map(renameExpr(_, cs, ps)))(expr.pos)
            case expr => expr
        }
    }
}

package wacc.frontend.semantics

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import cats.data.NonEmptyList

import wacc.frontend.{syntax, _import}
import wacc.frontend.semantics.Program as Prog

object SemanticsAnalyzer {

    def analyze(ast: syntax.Program): Either[NonEmptyList[SemanticError], Prog] = {
        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val importedAst: _import.Program = _import.Importer._import(ast)
        val renamedAst: _import.Program = Renamer.rename(importedAst)
        val scopeErrors: List[SemanticError] = errors.toList

        TypeChecker.typeCheck(renamedAst, functionTable.toMap, symbolTable.toMap) match {
            case Right(e: Prog) =>
                scopeErrors match {
                    case Nil => Right(e)
                    case e :: es =>
                        Left(NonEmptyList(e, es))
                }
            case Left(err: NonEmptyList[SemanticError]) => Left(err.appendList(scopeErrors))
        }

    }
}

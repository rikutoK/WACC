package wacc.frontend.semantics

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import cats.data.NonEmptyList

import wacc.frontend.{syntax}

object SemanticsAnalyzer {

    def analyze(ast: syntax.Program): Either[NonEmptyList[SemanticError], Program] = {
        implicit val symbolTable: MutableSymbolTable = mutable.Map()
        implicit val functionTable: MutableFunctionTable = mutable.Map()
        implicit val errors: ListBuffer[SemanticError] = ListBuffer()

        val importedAst: syntax.Program = Importer.load(ast)
        val renamedAst: syntax.Program = Renamer.rename(importedAst)
        val scopeErrors: List[SemanticError] = errors.toList

        TypeChecker.typeCheck(renamedAst, functionTable.toMap, symbolTable.toMap) match {
            case Right(e: Program) =>
                scopeErrors match {
                    case Nil => Right(e)
                    case e :: es =>
                        Left(NonEmptyList(e, es))
                }
            case Left(err: NonEmptyList[SemanticError]) => Left(err.appendList(scopeErrors))
        }

    }
}

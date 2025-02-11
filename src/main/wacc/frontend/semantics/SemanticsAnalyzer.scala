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

        val renamedAst: syntax.Program = Renamer.rename(ast)
        val scopeErrors: List[SemanticError] = errors.toList

        // kept for debugging front end tests
        if (scopeErrors.size > 0) {
            println("!!!!! SCOPE ERROR !!!!!")
        }

        TypeChecker.typeCheck(renamedAst, functionTable.toMap, symbolTable.toMap) match {
            case Right(e: Program) =>
                scopeErrors match {
                    case Nil     => Right(e)
                    case e :: es =>
                        // kept for debugging front end tests
                        println("!!!!!! ERROR ONLY IN SEMANTIC !!!!!")
                        Left(NonEmptyList(e, es))
                }
            case Left(err: NonEmptyList[SemanticError]) => Left(err.appendList(scopeErrors))
        }

    }
}

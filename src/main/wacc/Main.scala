package wacc

import scala.util.{Success, Failure}
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}
import wacc.backend.codegen.{CodeGenerator, format}

def main(args: Array[String]): Unit = {

    args.headOption match {
        case Some(filename) =>
            val parseResult = parser.parseFileFromFilename(filename)

            parseResult match
                case Success(ParsleySuccess(program)) =>
                    SemanticsAnalyzer.analyze(program) match
                        case Right(correctProgram) =>
                            println(CodeGenerator.generateAssembly(correctProgram).format())
                            sys.exit(SuccessCode)
                        case Left(errors) =>
                            errors.toList.foreach(err => println(err.formatWithFilename(filename)))
                            sys.exit(errors.head.errorCode)
                case Success(ParsleyFailure(error)) =>
                    println(error.format)
                    sys.exit(error.errorCode)
                case Failure(exception) => println(exception)

        case None => println("please enter an expression")
    }
}

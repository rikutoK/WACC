package wacc

import scala.util.{Success, Failure}
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}


def main(args: Array[String]): Unit = {
    println("hello WACC!")

    def success(msg: String) = {
        println(msg)
        sys.exit(0)
    }

    args.headOption match {
        case Some(filename) =>
            val parseResult = parser.parseFileFromFilename(filename)

            parseResult match
                case Success(ParsleySuccess(program)) =>
                    SemanticsAnalyzer.analyze(program) match
                        case Right(_) => success("Success")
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

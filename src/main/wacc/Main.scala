package wacc

import scala.util.{Success, Failure}
import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.syntax.parser
import wacc.syntax.SyntaxError
import wacc.semantics.{SemanticsAnalyzer, Program, SemanticError}
import cats.data.NonEmptyList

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

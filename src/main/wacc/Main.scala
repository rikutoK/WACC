package wacc

import scala.util.{Success, Failure}
import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.syntax.parser

def main(args: Array[String]): Unit = {
    println("hello WACC!")

    def throwError(err: Error) = {
        println(err.format)
        sys.exit(err.errorCode)
    }

    def success(msg: String) = {
        println(msg)
        sys.exit(0)
    }

    args.headOption match {
        case Some(filename) =>
            parser.parseFileFromFilename(filename) match {
                case Success(result) =>
                    result match {
                        case ParsleySuccess(value)        => success("Success")
                        case ParsleyFailure(error: Error) => throwError(error)
                    }
                case Failure(exception) => println(exception)
            }
        case None => println("please enter an expression")
    }
}

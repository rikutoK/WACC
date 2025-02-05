package wacc

import parsley.{Success, Failure}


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

        case Some(program) =>
            parser.parse(program) match {
                case Success(x)   => success("Success")
                case Failure(err) => throwError(err)
            }
        case None => println("please enter an expression")
    }
}

package wacc

import scala.util.{Success, Failure}
import java.nio.file.{Files, Paths, Path}
import java.nio.charset.StandardCharsets
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}
import wacc.backend.codegen.{CodeGenerator}

def main(args: Array[String]): Unit = {
    // Flag Defaults
    var isMain = true

    val (flags, filenames) = args.partition(arg => arg.startsWith("--") || arg.startsWith("-"))

    flags.foreach {
        case "--lib" | "-l" => isMain = false
        case other          => println(s"Unknown flag: $other")
    }

    filenames.headOption match {
        case Some(filename) =>
            val parseResult = parser.parseFileFromFilename(filename)

            parseResult match
                case Success(ParsleySuccess(program)) =>
                    SemanticsAnalyzer.analyze(program) match
                        case Right(correctProgram) =>
                            val path: Path = Paths.get(filename)
                            val outFile = path.getFileName().toString.split("\\.")(0) + ".s"
                            val outPath: Path = Paths.get(outFile)
                            val content: String = CodeGenerator
                                .generateAssembly(correctProgram, isMain)
                                .map(_.format())
                                .mkString
                            Files.write(outPath, content.getBytes(StandardCharsets.UTF_8))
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

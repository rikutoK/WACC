package wacc

import scala.util.{Success, Failure}
import java.nio.file.{Files, Paths, Path}
import java.nio.charset.StandardCharsets
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}
import wacc.backend.codegen.{CodeGenerator, FileCtx}

def main(args: Array[String]): Unit = {
    val (gdbFlag, otherArgs) = args.partition(_ == "--gdb")
    val enableGDB = gdbFlag.nonEmpty

    otherArgs.headOption match {
        case Some(filename) =>
            val parseResult = parser.parseFileFromFilename(filename)

            parseResult match
                case Success(ParsleySuccess(program)) =>
                    SemanticsAnalyzer.analyze(program) match
                        case Right(correctProgram) =>
                            val path: Path = Paths.get(filename)
                            val outFile = path.getFileName().toString.split("\\.")(0) + ".s"
                            val outPath: Path = Paths.get(outFile)

                            given mainFileCtx: FileCtx = FileCtx(filename, 1)
                            val sb = new StringBuilder
                            CodeGenerator
                                .generateAssembly(correctProgram, enableGDB)
                                .foreach(instruction => sb.append(instruction.format()))
                            val content: String = sb.toString()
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

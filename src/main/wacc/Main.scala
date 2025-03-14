package wacc

import scala.util.{Success, Failure}
import java.nio.file.{Files, Paths, Path}
import java.nio.charset.StandardCharsets
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}
import wacc.backend.codegen.{CodeGenerator, FileCtx}
import wacc.backend.codegen.Optimizer
import wacc.backend.codegen.PeepHole

def main(args: Array[String]): Unit = {
    // Flag Defaults
    var isMain = true
    var enableGDB = false
    var optimize = false

    val (flags, filenames) = args.partition(arg => arg.startsWith("--") || arg.startsWith("-"))

    flags.foreach {
        case "--lib" | "-l" => isMain = false
        case "--gdb" | "-g" => enableGDB = true
        case "--O" | "-O"   => optimize = true
        case other          => println(s"Unknown flag: $other")
    }

    if (enableGDB && optimize) {
        println("Debugging and optimization flags are mutually exclusive")
        sys.exit(1)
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

                            val newProgram = if (optimize) {
                                Optimizer.propagateConstants(correctProgram)
                            } else {
                                correctProgram
                            }

                            given mainFileCtx: FileCtx = FileCtx(filename, 1)
                            val instrs = if (optimize) {
                                PeepHole.optimize(
                                  CodeGenerator.generateAssembly(newProgram, isMain, enableGDB)
                                )
                            } else {
                                CodeGenerator.generateAssembly(newProgram, isMain, enableGDB)
                            }
                            val sb = new StringBuilder
                            instrs.foreach(instruction => sb.append(instruction.format()))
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

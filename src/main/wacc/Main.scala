package wacc

import scala.util.{Success, Failure}
import java.nio.file.{Files, Paths, Path}
import java.nio.charset.StandardCharsets
import cats.data.NonEmptyList

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}
import wacc.frontend.semantics.{SemanticsAnalyzer, Program, SemanticError}
import wacc.backend.codegen.{CodeGenerator, format}

def main(args: Array[String]): Unit = {
    val helloWorld = """.global main

.section .data
message:
    .asciz "Hello World!\n"

.section .text
main:
    // Write syscall (sys_write)
    mov x0, 1              // File descriptor 1 (stdout)
    ldr x1, =message       // Load address of message
    mov x2, 14             // Length of message
    mov x8, 64             // Syscall number for write
    svc 0                  // Invoke syscall

    // Exit syscall (sys_exit)
    mov x0, 0              // Exit code 0
    mov x8, 93             // Syscall number for exit
    svc 0                  // Invoke syscall

"""
    args.headOption match {
        case Some(filename) =>
            val parseResult = parser.parseFileFromFilename(filename)

            parseResult match
                case Success(ParsleySuccess(program)) =>
                    SemanticsAnalyzer.analyze(program) match
                        case Right(correctProgram) =>
                            val path: Path = Paths.get(filename)
                            val outFile = path.getFileName().toString.split("\\.")(0) + ".s"
                            val outPath: Path = Paths.get(outFile)
                            // val content = CodeGenerator.generateAssembly(correctProgram).format()
                            lazy val content = helloWorld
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

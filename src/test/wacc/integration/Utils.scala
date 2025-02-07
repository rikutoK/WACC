package wacc

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._
import wacc.syntax.parser

import scala.util.{Success, Failure}
import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.syntax.{Program}
import wacc.semantics.{SemanticsAnalyzer}

def readFile(path: Path): String =
    Files.readString(path)

// Gets the directories within a directory.
def getDirs(directory: String): List[String] = {
    Files
        .list(Paths.get(directory))
        .filter(Files.isDirectory(_))
        .map(_.getFileName.toString)
        .iterator
        .asScala
        .toList
}

// Recursively gets all the files in a directory.
def listFilePaths(directory: String): List[Path] = {
    val path = Paths.get(directory)
    Files.walk(path).iterator().asScala.filter(Files.isRegularFile(_)).toList
}

def get_compilation_result(filename: String): Int = {
    val parseResult = parser.parseFileFromFilename(filename)

    parseResult match
        case Success(ParsleySuccess(program)) =>
            SemanticsAnalyzer.analyze(program) match
                case Right(_) => SuccessCode
                case Left(errors) =>
                    println(s"Semantic Errors: ${errors.length}")
                    ErrorCode.SemanticError
        case Success(ParsleyFailure(error)) =>
            println("Syntax Errors")
            ErrorCode.SyntaxError
        case Failure(exception) => throw new AssertionError(exception)
}

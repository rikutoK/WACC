package wacc

import java.nio.file.{Files, Path, Paths}
import java.io.{InputStream, OutputStream, File, FileWriter}
import scala.io.Source
import scala.jdk.CollectionConverters._
import scala.util.{Success, Failure}
import scala.util.control.Breaks._
import scala.sys.process.stringSeqToProcess
import scala.collection.mutable.ListBuffer
import scala.util.matching.Regex

import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser}
import wacc.frontend.semantics.{SemanticsAnalyzer}
import wacc.backend.codegen.{CodeGenerator, FileCtx}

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

def get_compilation_result(
    filename: String,
    isMain: Boolean,
    enableGDB: Boolean = false
): (Option[String], Int) = {
    val parseResult = parser.parseFileFromFilename(filename)

    parseResult match
        case Success(ParsleySuccess(program)) =>
            SemanticsAnalyzer.analyze(program) match
                case Right(correctProgram) =>
                    given mainFileCtx: FileCtx = FileCtx(filename, 1)
                    (
                      Some(
                        CodeGenerator
                            .generateAssembly(correctProgram, isMain, enableGDB)
                            .map(_.format())
                            .mkString
                      ),
                      SuccessCode
                    )
                case Left(es) =>
                    (None, ErrorCode.SemanticError)
        case Success(ParsleyFailure(error)) =>
            (None, ErrorCode.SyntaxError)
        case Failure(exception) => throw new AssertionError(exception)
}

def writeToFile(filename: String, content: String): Unit = {
    val fw = new FileWriter(new File(filename))
    fw.write(content)
    fw.close()
}

def getFileIO(filename: String): (List[String], String, Int) = {
    val source = Source.fromFile(filename)
    val lines = source.getLines()

    var inputs: List[String] = List()
    val output = ListBuffer[String]()
    var exitCode: Int = 0

    breakable {
        while (lines.hasNext) {
            var line = lines.next()
            if (line.startsWith("# Input:")) then {
                inputs = line.strip().split(" ").toList.drop(2)
            } else if (line.startsWith("# Output:")) then {
                while (line.contains("#")) {
                    line = lines.next()
                    output += line.drop(2)
                }
            } else if (line.startsWith("# Exit:")) then {
                lines.next().drop(2).toIntOption match {
                    case Some(num) => exitCode = num
                    case None      => exitCode = 0
                }
            } else if (line.startsWith("# Program:")) then {
                break()
            }
        }
    }
    source.close()

    (inputs, output.init.mkString("\n"), exitCode)
}

def matchesFormat(expected: String, actual: String): Boolean = {
    val placeholderRegex = "#[^\\s#]+#"
    val parts = expected.split(placeholderRegex)
    val escapedParts = parts.map(Regex.quote)

    val placeholders = placeholderRegex.r.findAllIn(expected).toList
    val regexParts = escapedParts
        .zipAll(
          placeholders.map {
              case "#runtime_error#" => "fatal error: .*\n"
              case _                 => ".*"
          },
          "",
          ""
        )
        .flatMap { case (escaped, placeholder) => Seq(escaped, placeholder) }
    val regex = regexParts.mkString

    actual.matches(s"^$regex$$")
}

object CrossCompiler {
    def compile(source: String, target: String, withDebugInfo: Boolean = false): Int = {

        val process = Seq(
          "aarch64-linux-gnu-gcc",
          "-o",
          target,
          "-z",
          "noexecstack",
          "-march=armv8-a",
          source
        )

        val exitCode = if withDebugInfo then (process :+ "-g").! else process.!

        exitCode
    }
    def compileMultiple(source: List[String], target: String): Int = {
        val objectFiles = source.map { file =>
            val objFile = file.replace(".s", ".o")
            val compileCommand = Seq(
              "aarch64-linux-gnu-as",
              "-o",
              objFile,
              file
            )
            compileCommand.!
            objFile
        }

        val exitCode = Seq(
          "aarch64-linux-gnu-gcc",
          "-o",
          target,
          "-z",
          "noexecstack",
          "-march=armv8-a"
        ) ++ objectFiles

        exitCode.!
    }
}

object Qemu {
    def run(exe: String, inputs: List[String]): (String, Int) = {
        val process = new ProcessBuilder(
          "qemu-aarch64",
          "-L",
          "/usr/aarch64-linux-gnu/",
          exe
        ).redirectErrorStream(true).start()

        val stdin: OutputStream = process.getOutputStream
        val stdout: InputStream = process.getInputStream

        inputs.foreach(input => {
            stdin.write(s"$input\n".getBytes)
            stdin.flush()
        })
        stdin.close()

        val output = scala.io.Source.fromInputStream(stdout).mkString

        val exitCode = process.waitFor()

        (output, exitCode)
    }

    def runGDBServer(exe: String, inputs: List[String], port: Int): Process = {
        require(port > 1023)
        val process = new ProcessBuilder(
          "qemu-aarch64",
          "-L",
          "/usr/aarch64-linux-gnu/",
          "-g",
          port.toString(),
          exe
        ).redirectErrorStream(true).start()
        val stdin: OutputStream = process.getOutputStream

        inputs.foreach(input => {
            stdin.write(s"$input\n".getBytes)
            stdin.flush()
        })
        stdin.close()
        process
    }
}

object GDBRunner {
    def run(exe: String, remotePort: Int, cmds: List[String]): (String, Int) = {
        val process = new ProcessBuilder(
          "gdb-multiarch",
          "-ex",
          "set architecture aarch64",
          "-ex",
          "set debuginfod enabled off",
          "-ex",
          //   "set sysroot '/usr/aarch64-linux-gnu'",
          "set sysroot /",
          "-ex",
          s"target remote :$remotePort",
          "--silent",
          "--nx",
          exe
        ).redirectErrorStream(true).start()

        val stdin: OutputStream = process.getOutputStream
        val stdout: InputStream = process.getInputStream

        cmds.foreach(cmd => {
            stdin.write(s"$cmd\n".getBytes)
            stdin.flush()
        })
        stdin.close()

        val output = scala.io.Source.fromInputStream(stdout).mkString

        val exitCode = process.waitFor()

        (output, exitCode)
    }
}

object ElfReader {
    def run(exe: String): (String, Int) = {
        val process = new ProcessBuilder(
          "readelf",
          "-w",
          exe
        ).redirectErrorStream(true).start()

        val stdout: InputStream = process.getInputStream

        val output = scala.io.Source.fromInputStream(stdout).mkString
        val exitCode = process.waitFor()

        (output, exitCode)
    }
}

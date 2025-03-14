package wacc

import java.nio.file.{Files, Path, Paths}
import org.scalatest.funspec.AnyFunSpec
import scala.collection.mutable.ListBuffer
import scala.io.Source
import scala.util.matching.Regex


class ValidProgramTest extends AnyFunSpec {

    def check_compilation_success(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString(), true)
                assert(parse_result._2 == code)
            }
        }
    }

    def extractImportFilePaths(filename: String): List[Path] = {
        val source = Source.fromFile(filename)
        val importPattern: Regex = """import\s+"([^"]+)"""".r

        try {
            source
                .getLines()
                .collect { case importPattern(filePath) =>
                    Paths.get(filePath)
                }
                .toList
        } finally {
            source.close()
        }
    }

    def check_import_compilation_success(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString(), true)
                assert(parse_result._2 == code)
            }
        }
    }

    def get_compilation_results(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString(), true)
                assert(parse_result._2 == code)
                val assembly = parse_result._1 match {
                    case Some(asm) => asm
                    case None      => fail("An assembly should have been produced.")
                }
                // println(assembly)
                val tempAsm: Path = Files.createTempFile("asm-", ".s")
                writeToFile(tempAsm.toString(), assembly)
                val tempExe: Path = Files.createTempFile("exe-", "")

                val compileExitCode = CrossCompiler.compile(tempAsm.toString, tempExe.toString())

                assert(compileExitCode == 0, "Cross Compilation Failed")

                val (inputs, expectedOutput, expectedExitCode) = getFileIO(filepath.toString())
                val (output, exitCode) = Qemu.run(tempExe.toString(), inputs)
                assert(exitCode == expectedExitCode)
                assert(
                  matchesFormat(expectedOutput, output),
                  s"\nExpected: $expectedOutput\ngot: $output"
                )
            }
        }
    }

    // for these tests, each directory contains
    def get_import_compilation_results(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        var tempAsm: Path = Files.createTempFile("asm-", ".s")
        val tempAsmList: ListBuffer[String] = ListBuffer()
        val mainFilepath = filepaths.filter(_.getFileName.toString().contains("Main")).head
        val importFilepaths = extractImportFilePaths(mainFilepath.toString()) ++ List(mainFilepath)

        for (filepath <- importFilepaths) {
            val parse_result = get_compilation_result(filepath.toString(), filepath == mainFilepath)
            assert(parse_result._2 == code)
            val assembly = parse_result._1 match {
                case Some(asm) => asm
                case None      => fail("An assembly should have been produced.")
            }
            tempAsm = Files.createTempFile("asm-", ".s")
            writeToFile(tempAsm.toString(), assembly)
            tempAsmList += tempAsm.toString
        }

        val tempExe: Path = Files.createTempFile("exe-", "")

        val compileExitCode = CrossCompiler.compileMultiple(tempAsmList.toList, tempExe.toString())

        assert(compileExitCode == 0, "Cross Compilation Failed")

        val (inputs, expectedOutput, expectedExitCode) = getFileIO(mainFilepath.toString())
        val (output, exitCode) = Qemu.run(tempExe.toString(), inputs)
        assert(exitCode == expectedExitCode)
        assert(
          matchesFormat(expectedOutput, output),
          s"\nExpected: $expectedOutput\ngot: $output"
        )
    }

    ignore("Expects no errors") {
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                if (subDir == "import") {
                    check_import_compilation_success(s"$testDir/$subDir", code = SuccessCode)
                } else {
                    check_compilation_success(s"$testDir/$subDir", code = SuccessCode)
                }
            }

        }
    }

    val excludeDirs = List("advanced", "standard_library", "import")

    describe("Expects correct output") {
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            if (!excludeDirs.contains(subDir)) {
                describe(subDir) {
                    get_compilation_results(s"$testDir/$subDir", code = SuccessCode)
                }
            } else {
                it(subDir) { pending }
            }
        }
    }

    describe("Successfully compiles multiple files") {
        pending
        val testDir = "src/test/wacc/wacc_examples/valid/import"
        for (packageDir <- getDirs(testDir)) {
            it(s"Compiling import test: $packageDir") {
                get_import_compilation_results(
                  s"$testDir/$packageDir",
                  code = SuccessCode
                )
            }
        }
    }

    describe("Successfully compiles standard library") {
        pending
        val testDir = "src/test/wacc/wacc_examples/valid/standard_library"
        for (packageDir <- getDirs(testDir)) {
            it(s"Compiling standard library test: $packageDir") {
                get_import_compilation_results(
                  s"$testDir/$packageDir",
                  code = SuccessCode
                )
            }
        }
    }
}

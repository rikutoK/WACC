package wacc

import java.nio.file.{Files, Path}
import org.scalatest.funspec.AnyFunSpec

class ValidProgramTest extends AnyFunSpec {

    def check_compilation_success(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString())
                assert(parse_result._2 == code)
            }
        }
    }

    def get_compilation_results(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString())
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

    ignore("Expects no errors") {
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                check_compilation_success(s"$testDir/$subDir", code = SuccessCode)
            }

        }
    }

    val excludeDirs = List("advanced", "function", "runtimeErr", "while")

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

    it("assignment") {
        val filename = "src/test/wacc/wacc_examples/valid/array/lenArrayIndex.wacc"
        val (result, code) = get_compilation_result(filename)
        result match {
            case Some(value) => println(value)
            case None        => println("failed")
        }
    }
}

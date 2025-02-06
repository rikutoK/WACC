package wacc

import org.scalatest.funspec.AnyFunSpec

class InvalidProgramTest extends AnyFunSpec {

    def check_invalid_files(directory: String): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = is_parse_successful(filepath)
                assert(!parse_result)
            }
        }
    }

    describe("Expects Syntax Errors") {
        val testDir = "src/test/wacc/wacc_examples/invalid/syntaxErr"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                check_invalid_files(s"$testDir/$subDir")
            }
        }
    }

    ignore("Expects Semantic Errors") {
        val testDir = "src/test/wacc/wacc_examples/invalid/semanticErr"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                check_invalid_files(s"$testDir/$subDir")
            }
        }
    }
}

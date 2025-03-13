package wacc

import org.scalatest.funspec.AnyFunSpec

class InvalidProgramTest extends AnyFunSpec {

    def check_compilation_success(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString(), isMain = true)
                assert(parse_result._2 == code)
            }
        }
    }

    describe("Expects Syntax Errors") {
        val testDir = "src/test/wacc/wacc_examples/invalid/syntaxErr"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                check_compilation_success(s"$testDir/$subDir", code = ErrorCode.SyntaxError)
            }
        }
    }

    describe("Expects Semantic Errors") {
        val testDir = "src/test/wacc/wacc_examples/invalid/semanticErr"
        for (subDir <- getDirs(testDir)) {
            describe(subDir) {
                check_compilation_success(s"$testDir/$subDir", code = ErrorCode.SemanticError)
            }
        }
    }
}

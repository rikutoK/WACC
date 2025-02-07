package wacc

import org.scalatest.funspec.AnyFunSpec

class ValidProgramTest extends AnyFunSpec {

    def check_compilation_results(directory: String, code: Int): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = get_compilation_result(filepath.toString())
                assert(parse_result == code)
            }
        }
    }
    val testSets: Set[String] = Set("basic")

    describe("Expects no errors") {
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            // if (testSets.contains(subDir)) {
            describe(subDir) {
                check_compilation_results(s"$testDir/$subDir", code = SuccessCode)
            }
            // }

        }
    }
}

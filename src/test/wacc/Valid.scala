package wacc

import org.scalatest.funspec.AnyFunSpec

class ValidProgramTest extends AnyFunSpec {

    def check_invalid_files(directory: String): Unit = {
        val filepaths = listFilePaths(directory)
        for (filepath <- filepaths) {
            val filename = filepath.getFileName.toString()
            it(filename) {
                val parse_result = is_parse_successful(filepath)
                assert(parse_result)
            }
        }
    }

    val testSets: Set[String] = Set("basic")

    describe("Expects no errors") {
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            // if (testSets.contains(subDir)) {
                describe(subDir) {
                    check_invalid_files(s"$testDir/$subDir")
                }
            // }
            
        }
    }
}

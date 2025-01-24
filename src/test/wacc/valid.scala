package wacc

import org.scalatest.funsuite.AnyFunSuite

class ValidProgramTest extends AnyFunSuite {

    test("basic programs") {
        check_valid_files("src/test/wacc/wacc_examples/valid/basic")
    }

    // test("valid array programs") {
    //     check_valid_files("src/test/wacc/wacc_examples/valid/array")
    // }
}
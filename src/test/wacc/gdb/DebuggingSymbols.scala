package wacc

import java.nio.file.{Files}
import org.scalatest.funspec.AnyFunSpec

class GDBTest extends AnyFunSpec {

    var port = 1234 - 1
    def getPort(): Int = {
        port += 1
        port
    }

    def getGDBAnnotated(filename: String, tempFile: Boolean = true): String = {
        val (result, code) = get_compilation_result(filename, isMain = true, enableGDB = true)
        assert(code == SuccessCode)
        val assembly = result match {
            case Some(value) => value
            case None        => fail("An assembly should have been produced.")
        }
        // println(assembly)
        val asmFilename: String = if (tempFile) then {
            Files.createTempFile("asm-", ".s").toString()
        } else {
            filename.split("\\.")(0) + ".s"
        }

        writeToFile(asmFilename, assembly)

        asmFilename
    }

    def testGDB(
        asmFileName: String,
        cmds: List[String],
        inputs: List[String] = List(),
        tempFile: Boolean = true
    ): (String, String) = {
        val exeFilename: String = if (tempFile) then {
            Files.createTempFile("exe-", "").toString()
        } else {
            asmFileName.split("\\.")(0)
        }

        val compileExitCode = CrossCompiler.compile(asmFileName, exeFilename, withDebugInfo = true)
        assert(compileExitCode == 0, "Cross Compilation Failed")

        val remotePort = getPort()
        val process = Qemu.runGDBServer(exeFilename, inputs, remotePort)
        val gdbSetupCmd = List()
        val (output, _) = GDBRunner.run(exeFilename, remotePort, gdbSetupCmd ++ cmds)

        process.destroy()
        (exeFilename, output)
    }

    // val testSubDirs = List("advanced", "standard_library", "import")
    // passes: List("basic")
    val testSubDirs = List("basic", "variables", "function")

    describe("Expects no DWARF errors") {
        pending
        val testDir = "src/test/wacc/wacc_examples/valid"
        for (subDir <- getDirs(testDir)) {
            if (testSubDirs.contains(subDir)) {
                val filepaths = listFilePaths(s"$testDir/$subDir")
                for (filepath <- filepaths) {
                    val filename = filepath.getFileName.toString()
                    it(s"$subDir/$filename") {
                        val cmds = List(
                          "b main",
                          "c",
                          "bt",
                          "info locals",
                          "info scope main",
                          "info static",
                          "info functions",
                          "info variables",
                          "info frame",
                          "q"
                        )
                        val asmFile = getGDBAnnotated(filepath.toString())
                        println(asmFile)
                        val (inputs, expectedOutput, expectedExitCode) =
                            getFileIO(filepath.toString())
                        val (exeFile, output) = testGDB(asmFile, cmds, inputs)
                        println(exeFile)
                        val outputFile = Files.createTempFile("out-", ".txt").toString()
                        writeToFile(outputFile, output)
                        println(outputFile)
                        val elfFile = Files.createTempFile("elf-", ".txt").toString()
                        val (debugInfo, exitCode) = ElfReader.run(exeFile)
                        writeToFile(elfFile, debugInfo)
                        println(elfFile)
                        assert(exitCode == SuccessCode)
                        assert(!output.contains("Dwarf Error"))
                        assert(!output.contains("(gdb) No stack."))
                    }
                }
            } else {
                it(subDir) { pending }
            }
        }
    }

    it("Successfully compiles test.wacc") {
        val filename = "src/test/wacc/gdb/examples/test.wacc"
        val asmFileName = getGDBAnnotated(filename, tempFile = false)
        val cmds = List(
          "b main",
          "c",
          "bt",
          "info functions",
          "info variables",
          "info frame"
        )
        val (exeFile, output) = testGDB(asmFileName, cmds, tempFile = false)
        assert(!output.contains("Dwarf Error"))
        assert(!output.contains("(gdb) No stack."))
    }

    it("From assembly") {
        val asmFileName = "src/test/wacc/gdb/examples/temp.s"
        val cmds = List(
          "b main",
          "c",
          "bt",
          "info functions",
          "info variables",
          "info frame"
        )
        val (exeFile, output) = testGDB(asmFileName, cmds, tempFile = false)
        assert(!output.contains("Dwarf Error"))
        assert(!output.contains("(gdb) No stack."))
    }

    it("Breakpoint on function entry") {
        pending
    }

    it("Variable inspection in main()") {
        pending
    }

    it("Check line numbers in debug symbols") {
        pending
    }

    it("Breakpoint inside function") {
        pending
    }

    it("Check function return value") {
        pending
    }

    it("Can inspect memory allocation") {
        pending
    }

    it("Be able to change a variable value") {
        pending
    }

    it("Stack trace on crash") {
        pending
    }

    it("Set a conditional breakpoint") {
        pending
    }

    it("Test debugger control flow (continue, next, step)") {
        pending
    }

    it("Verify watchpoints for variable changes") {
        pending
    }

    it("Validate debugger with multi-file projects") {
        pending
    }
}

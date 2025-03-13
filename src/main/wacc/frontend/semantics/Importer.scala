package wacc.frontend.semantics

import scala.util.{Success, Failure}

import wacc.frontend.{syntax}
import parsley.{Result, Success => ParsleySuccess, Failure => ParsleyFailure}

import wacc.frontend.syntax.{parser, SyntaxError}

object Importer {

    private def compileLibraries(imports: List[String]): List[Option[syntax.Program]] = {
        imports.map(dir =>
            parser.parseFileFromFilename(dir) match {
                case Success(ParsleySuccess(program)) => Some(program)
                case Success(ParsleyFailure(error)) =>
                    println(error.format)
                    sys.exit(error.errorCode)
                    None
                case Failure(exception) =>
                    println(exception)
                    None
            }
        )
    }

    // just goes through the process of adding ExternalFun to the Program
    private def importSingle(
        importedFile: syntax.Program,
        curFile: syntax.Program
    ): syntax.Program = {

        val functions: List[syntax.Fun] = importedFile.fs.collect { case f: syntax.Fun => f }
        val externalFuns: List[syntax.ExternalFun] = functions
            .filter(_.isPublic)
            .map(fun => syntax.ExternalFun(fun.retT, fun.name, fun.params, fun.body)(fun.pos))

        syntax.Program(curFile.imports, curFile.fs ++ externalFuns, curFile.main)(curFile.pos)
    }

    def load(curFile: syntax.Program): syntax.Program = {

        val otherLibraries = compileLibraries(curFile.imports)

        otherLibraries
            .collect { case Some(program) => program }
            .foldRight(curFile)(importSingle)
    }
}

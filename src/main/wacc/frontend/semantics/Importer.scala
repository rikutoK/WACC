package wacc.frontend._import

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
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

    def convertToImportAST(curFile: syntax.Program): Program = {
        Program(
          curFile.fs.map(fun =>
              Fun(fun.isPublic, fun.retT, fun.name, fun.params, fun.body)(fun.pos)
          ),
          curFile.main
        )(curFile.pos)
    }

    // just goes through the process of adding ExternalFun to the Program
    private def _importSingle(importedFile: syntax.Program, curFile: Program): Program = {

        val externalFuns: List[ExternalFun] = importedFile.fs
            .filter(_.isPublic)
            .map(fun => ExternalFun(fun.retT, fun.name, fun.params, fun.body)(fun.pos))

        Program(curFile.fs ++ externalFuns, curFile.main)(curFile.pos)
    }

    def _import(curFile: syntax.Program): Program = {

        val otherLibraries = compileLibraries(curFile.imports)

        val curFileConverted = convertToImportAST(curFile)

        otherLibraries
            .collect { case Some(program) => program }
            .foldRight(curFileConverted)(_importSingle)
    }
}

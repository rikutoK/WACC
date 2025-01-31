package wacc

sealed trait SemanticError {
    def message: String
}

object SemanticsAnalyzer {
    def rename(ast: Program): Either[List[SemanticError], (Program, Map[String, String])] = ???

    def typeCheck(ast: Program, symTable: Map[String, String]): Either[List[SemanticError], Program] = ???

    def analyze(ast: Program): Either[List[SemanticError], Program] =
        for {
            (flattenedAst, symTable) <- rename(ast)
            typeCheked <- typeCheck(flattenedAst, symTable)
        } yield typeCheked
}

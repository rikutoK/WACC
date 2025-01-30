package wacc

sealed trait SemanticError {
    def message: String
}

object SemanticsAnalyzer {
    def rename(ast: AST): Either[List[SemanticError], (AST, Map[String, String])] = ???

    def typeCheck(ast: AST, symTable: Map[String, String]): Either[List[SemanticError], AST] = ???

    def analyze(ast: AST): Either[List[SemanticError], AST] =
        for {
            (flattenedAst, symTable) <- rename(ast)
            typeCheked <- typeCheck(flattenedAst, symTable)
        } yield typeCheked
}

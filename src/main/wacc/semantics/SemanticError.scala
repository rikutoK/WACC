package wacc.semantics

import wacc.{ErrorCode, ErrorLines}

case class SemanticError(pos: (Int, Int), source: Option[String], errorLines: ErrorLines)
    extends Error {
    val errorCode: Int = ErrorCode.SemanticError

    val info: ErrorLines = errorLines

    def format: String = {
        return s"Semantic Error${source match {
                case Some(s) => s"\nIn $s"
                case None    => ""
            }}\n${errorLines.format()}"
    }
}

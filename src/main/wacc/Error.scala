package wacc

sealed trait Error {
    val errorCode: Int
    val pos: (Int, Int)
    def format: String
}

object ErrorCode {
    val SyntaxError: Int = 100
    val SemanticError: Int = 200
}

case class SyntaxError(pos: (Int, Int)) extends Error {
    override val errorCode: Int = ErrorCode.SyntaxError

    override def format: String = ???

}

case class SemanticError(pos: (Int, Int)) extends Error {
    override val errorCode: Int = ErrorCode.SemanticError

    override def format: String = ???

}

package wacc

private[wacc] trait Error {
    val errorCode: Int
    val pos: (Int, Int)
    val info: ErrorLines
    val source: Option[String]
    def format: String
}

sealed trait ErrorInfo {
    def format(): String
}
case class LineErrorInfo(
    line: String,
    linesBefore: Seq[String],
    linesAfter: Seq[String],
    lineNum: Int,
    errorPointsAt: Int,
    errorWidth: Int
) extends ErrorInfo {
    override def format(): String = {
        val before = linesBefore.mkString("\n")
        val after = linesAfter.mkString("\n")
        val pointer = " " * errorPointsAt + "^" * math.max(1, errorWidth)

        s"""|
            |Error at line $lineNum, position $errorPointsAt:
            |$before
            |> $line
            |  $pointer
            |$after
            |""".stripMargin.trim
    }
}

sealed trait ErrorLines {
    def format(): String
}
case class VanillaError(
    unexpected: Option[ErrorItem],
    expecteds: Set[ErrorItem],
    reasons: Set[String],
    lineInfo: ErrorInfo
) extends ErrorLines {
    override def format(): String = {
        val unexpectedStr = unexpected.map(_.format()).getOrElse("")
        val expectedStr =
            if (expecteds.nonEmpty) {
                expecteds.toList match {
                    case Nil         => ""
                    case head :: Nil => head.format()
                    case multiple =>
                        multiple.init.map(_.format()).mkString(", ") + " or " + multiple.last
                            .format()
                }
            } else ""
        val reasonStr = if (reasons.nonEmpty) ("HINT: " + reasons.mkString(";\n")) else ""
        val lineInfoString = lineInfo.format()

        s"$lineInfoString\nUnexpected $unexpectedStr\nExpected $expectedStr\n$reasonStr"
    }
}
case class SpecializedError(msgs: Set[String]) extends ErrorLines {
    override def format(): String = if (msgs.nonEmpty) (msgs.mkString(", ")) else ""
}

sealed trait ErrorItem {
    def format(): String
}
case class ErrorRaw(item: String) extends ErrorItem {
    override def format(): String = item
}
case class ErrorNamed(item: String) extends ErrorItem {
    override def format(): String = item
}
case object ErrorEndOfInput extends ErrorItem {
    override def format(): String = "end of input"
}

val SuccessCode: Int = 0

object ErrorCode {
    val SyntaxError: Int = 100
    val SemanticError: Int = 200
}

package wacc

import parsley.errors.{ErrorBuilder}
import parsley.errors.Token
import parsley.errors.tokenextractors.TillNextWhitespace

sealed trait Error {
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
            if (expecteds.nonEmpty) (expecteds.map(_.format()).mkString(", ")) else ""
        val reasonStr = if (reasons.nonEmpty) (reasons.mkString("; ") + "\n") else ""
        val lineInfoString = lineInfo.format()

        s"$lineInfoString\nunexpected '$unexpectedStr'\nexpected '$expectedStr'$reasonStr"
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

class WaccErrorBuilder extends parsley.errors.ErrorBuilder[wacc.Error] {

    type Position = (Int, Int)
    type Source = Option[String]
    type ErrorInfoLines = ErrorLines
    type Item = ErrorItem
    type Raw = ErrorRaw
    type Named = ErrorNamed
    type EndOfInput = ErrorEndOfInput.type
    type Message = String
    type Messages = Set[String]
    type ExpectedItems = Set[ErrorItem]
    type ExpectedLine = Set[ErrorItem]
    type UnexpectedLine = Option[ErrorItem]
    type LineInfo = ErrorInfo

    override def build(pos: Position, source: Source, lines: ErrorInfoLines): Error =
        SyntaxError(pos, source, lines)

    override def pos(line: Int, col: Int): Position = (line, col)

    override def source(sourceName: Option[String]): Source = sourceName

    override def vanillaError(
        unexpected: UnexpectedLine,
        expected: ExpectedLine,
        reasons: Messages,
        line: LineInfo
    ): ErrorInfoLines = VanillaError(
      unexpected,
      expected,
      reasons,
      line
    )

    override def specializedError(msgs: Messages, line: LineInfo): ErrorInfoLines =
        SpecializedError(msgs)

    override def combineExpectedItems(alts: Set[Item]): ExpectedItems = alts

    override def combineMessages(alts: Seq[Message]): Messages = alts.toSet

    override def unexpected(item: Option[Item]): UnexpectedLine = item

    override def expected(alts: ExpectedItems): ExpectedLine = alts

    override def reason(reason: String): Message = reason

    override def message(msg: String): Message = msg

    override def lineInfo(
        line: String,
        linesBefore: Seq[String],
        linesAfter: Seq[String],
        lineNum: Int,
        errorPointsAt: Int,
        errorWidth: Int
    ): LineInfo = LineErrorInfo(line, linesBefore, linesAfter, lineNum, errorPointsAt, errorWidth)

    override val numLinesBefore: Int = 0

    override val numLinesAfter: Int = 0

    override def raw(item: String): Raw = ErrorRaw(item)

    override def named(item: String): Named = ErrorNamed(item)

    override val endOfInput: EndOfInput = ErrorEndOfInput

    override def unexpectedToken(
        cs: Iterable[Char],
        amountOfInputParserWanted: Int,
        lexicalError: Boolean
    ): Token = TillNextWhitespace.unexpectedToken(cs, amountOfInputParserWanted)
}

object ErrorCode {
    val SyntaxError: Int = 100
    val SemanticError: Int = 200
}

case class SyntaxError(pos: (Int, Int), source: Option[String], errorLines: ErrorLines)
    extends Error {
    override val errorCode: Int = ErrorCode.SyntaxError

    override val info: ErrorLines = errorLines

    override def format: String = {
        return s"Syntax Error${source match {
                case Some(s) => s"\nIn $s"
                case None    => ""
            }}\n${errorLines.format()}"
    }
}

case class SemanticError(pos: (Int, Int), source: Option[String], errorLines: ErrorLines)
    extends Error {
    override val errorCode: Int = ErrorCode.SemanticError

    override val info: ErrorLines = errorLines

    override def format: String = {
        return s"Semantic Error${source match {
                case Some(s) => s"\nIn $s"
                case None    => ""
            }}\n${errorLines.format()}"
    }
}

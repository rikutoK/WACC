package wacc.frontend.syntax

import parsley.errors.Token
import parsley.errors.tokenextractors.TillNextWhitespace

import wacc.{
    Error,
    ErrorLines,
    ErrorCode,
    ErrorItem,
    ErrorRaw,
    ErrorNamed,
    ErrorEndOfInput,
    ErrorInfo,
    LineErrorInfo,
    VanillaError,
    SpecializedError
}

class WaccErrorBuilder extends parsley.errors.ErrorBuilder[SyntaxError] {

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

    override def build(pos: Position, source: Source, lines: ErrorInfoLines): SyntaxError =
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

case class SyntaxError(pos: (Int, Int), source: Option[String], errorLines: ErrorLines)
    extends Error {
    val errorCode: Int = ErrorCode.SyntaxError

    val info: ErrorLines = errorLines

    def format: String = {
        return s"Syntax Error${source match {
                case Some(s) => s"\nIn $s"
                case None    => ""
            }}\n${errorLines.format()}"
    }
}

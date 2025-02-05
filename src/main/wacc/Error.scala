package wacc

import parsley.errors.{ErrorBuilder}
import parsley.errors.Token
import parsley.errors.tokenextractors.TillNextWhitespace

sealed trait Error {
    val errorCode: Int
    val pos: (Int, Int)
    val info: ErrorLines
    def format: String
}

sealed trait ErrorLines
case class VanillaError(
    unexpected: Option[ErrorItem],
    expecteds: Set[ErrorItem],
    reasons: Set[String]
) extends ErrorLines
case class SpecializedError(msgs: Set[String]) extends ErrorLines

sealed trait ErrorItem
case class ErrorRaw(item: String) extends ErrorItem
case class ErrorNamed(item: String) extends ErrorItem
case object ErrorEndOfInput extends ErrorItem

class WaccErrorBuilder extends parsley.errors.ErrorBuilder[wacc.Error] {

    type Position = (Int, Int)
    type Source = Unit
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
    type LineInfo = Unit

    override def build(pos: Position, source: Source, lines: ErrorInfoLines): Error =
        SyntaxError(pos, lines)

    override def pos(line: Int, col: Int): Position = (line, col)

    override def source(sourceName: Option[String]): Source = ()

    override def vanillaError(
        unexpected: UnexpectedLine,
        expected: ExpectedLine,
        reasons: Messages,
        line: LineInfo
    ): ErrorInfoLines = VanillaError(
      unexpected,
      expected,
      reasons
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
    ): LineInfo = ()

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

// adjust format function to produce a proper error output

case class SyntaxError(pos: (Int, Int), errorLines: ErrorLines) extends Error {
    override val errorCode: Int = ErrorCode.SyntaxError

    override val info: ErrorLines = errorLines

    override def format: String = {
        return "Syntax Error:"
    }
}

case class SemanticError(pos: (Int, Int), errorLines: ErrorLines) extends Error {
    override val errorCode: Int = ErrorCode.SemanticError

    override val info: ErrorLines = errorLines

    override def format: String = {
        return "Semantic Error:"
    }
}

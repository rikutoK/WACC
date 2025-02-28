package wacc.frontend.semantics

import scala.io.Source

import wacc.{ErrorCode, ErrorItem}

case class SemanticError(
    pos: (Int, Int),
    unexpected: Option[ErrorItem],
    expecteds: Set[ErrorItem],
    reasons: Set[String]
) extends Error {
    val errorCode: Int = ErrorCode.SemanticError

    def format: String = {
        return s"Semantic Error at (${pos._1}, ${pos._2})"
    }

    def formatWithFilename(filename: String): String = {
        val lineNumber = pos._1
        val columnNumber = pos._2

        val unexpectedStr = unexpected.map(_.format()).getOrElse("")
        val unexpectedMsg =
            if (unexpectedStr.nonEmpty) ("unexpected " + unexpectedStr + "\n") else ""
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
        val expectedMsg = if (expectedStr.nonEmpty) ("expected " + expectedStr + "\n") else ""

        try {
            val lines = Source.fromFile(filename).getLines().toList
            if (lineNumber > 0 && lineNumber <= lines.length) {
                val errorLine = lines(lineNumber - 1) // Adjust for 0-based index
                val pointerLine = " " * (columnNumber - 1) + "^" // Spaces then caret
                val reasonMsg = if (reasons.nonEmpty) ("HINT: " + reasons.mkString(";\n")) else ""

                s"Semantic Error at $filename:$lineNumber:$columnNumber\n$errorLine\n" +
                    s"$pointerLine\n$unexpectedMsg$expectedMsg\n$reasonMsg"
            } else {
                s"Semantic Error at $filename:$lineNumber:$columnNumber (Line not found)"
            }
        } catch {
            case _: Exception =>
                s"Semantic Error at $filename:$lineNumber:$columnNumber (File not found)"
        }
    }
}

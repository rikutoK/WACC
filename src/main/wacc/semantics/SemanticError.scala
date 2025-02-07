package wacc.semantics

import scala.io.Source

import wacc.{ErrorCode, ErrorLines}

case class SemanticError(pos: (Int, Int))
    extends Error {
    val errorCode: Int = ErrorCode.SemanticError

    def format: String = {
        return s"Semantic Error at (${pos._1}, ${pos._2})"
    }

    def formatWithFilename(filename: String): String = {
        val lineNumber = pos._1
        val columnNumber = pos._2

        try {
            val lines = Source.fromFile(filename).getLines().toList
            if (lineNumber > 0 && lineNumber <= lines.length) {
                val errorLine = lines(lineNumber - 1) // Adjust for 0-based index
                val pointerLine = " " * (columnNumber - 1) + "^" // Spaces then caret

                s"Semantic Error at $filename:$lineNumber:$columnNumber\n$errorLine\n$pointerLine"
            } else {
                s"Semantic Error at $filename:$lineNumber:$columnNumber (Line not found)"
            }
        } catch {
            case _: Exception => s"Semantic Error at $filename:$lineNumber:$columnNumber (File not found)"
        }
    }
}

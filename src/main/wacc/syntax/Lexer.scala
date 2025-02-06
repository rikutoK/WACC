package wacc.syntax

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.Basic
import parsley.token.descriptions.*
import parsley.token.errors.ErrorConfig
import parsley.token.errors.{Reason, LabelAndReason}

val errConfig = new ErrorConfig {
  override def labelSymbol = Map(
    "done" -> Reason("'done' signifies the end of a while body"),
    "else" -> Reason("every if statement requires an 'else"),
    "fi" -> Reason("'fi' signifies the end of an if body"),
    ";" -> Reason("';' chains two statements together"),
    ")" -> Reason("brackets should be closed"),
    "=" -> LabelAndReason("invalid assignment or variable declaration", "assignment"),
    "end" -> Reason("'end' signifies the end of a block or function")
  )
}

object lexer {
    private val desc = LexicalDesc.plain.copy(
      nameDesc = NameDesc.plain.copy(
        identifierStart = Basic(c => c.isLetter || c == '_'),
        identifierLetter = Basic(c => c.isLetterOrDigit || c == '_')
      ),
      spaceDesc = SpaceDesc.plain.copy(
        lineCommentStart = "#",
        lineCommentAllowsEOF = true
      ),
      symbolDesc = SymbolDesc.plain.copy(
        hardKeywords = Set(
          "int",
          "bool",
          "true",
          "false",
          "char",
          "string",
          "pair",
          "begin",
          "end",
          "is",
          "skip",
          "read",
          "free",
          "return",
          "exit",
          "print",
          "println",
          "if",
          "then",
          "else",
          "fi",
          "while",
          "do",
          "done",
          "begin",
          "end",
          "newpair",
          "call",
          "fst",
          "snd",
          "null",
          "len",
          "ord",
          "chr"
        ),
        hardOperators = Set(
          "!",
          "-",
          "*",
          "/",
          "%",
          "+",
          ">",
          ">=",
          "<",
          "<=",
          "==",
          "!=",
          "&&",
          "||",
          "="
        )
      ),
      numericDesc = NumericDesc.plain,
      textDesc = TextDesc.plain.copy(
        escapeSequences = EscapeDesc.plain.copy(
          escBegin = '\\',
          literals = Set('\'', '\"', '\\'),
          mapping = Map(
            "0" -> 0x00,
            "b" -> 0x08,
            "t" -> 0x09,
            "n" -> 0x0a,
            "f" -> 0x0c,
            "r" -> 0x0d
          )
        ),
        graphicCharacter = Basic(c => c >= ' ' && !Set('\\', '\'', '"').contains(c))
      )
    )

    private val lexer = Lexer(desc, errConfig)

    val char = lexer.lexeme.character.ascii
    val string = lexer.lexeme.string.ascii
    val integer = lexer.lexeme.integer.decimal32
    val digit = parsley.character.digit
    val identifier = lexer.lexeme.names.identifier
    val implicits = lexer.lexeme.symbol.implicits

    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}

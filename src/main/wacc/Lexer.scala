package wacc

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.Basic
import parsley.token.descriptions.*

object lexer {
    private val desc = LexicalDesc.plain.copy(
      nameDesc = NameDesc.plain.copy(
        identifierStart = Basic(_.isLetter),
        identifierLetter = Basic(_.isLetterOrDigit)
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
          literals = Set(
            // '\u0000',
            // '\b',
            // '\t',
            // '\n',
            // '\f',
            // '\r',
            // '\"',
            // '\'',
            // '\\',
            '0', 'b', 't', 'n', 'f', 'r', '"', '\'', '\\'
          )
        )
      )
    )

    private val lexer = Lexer(desc)

    val integer = lexer.lexeme.integer.decimal32
    val implicits = lexer.lexeme.symbol.implicits

    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}

package wacc

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.Basic
import parsley.token.descriptions.*
import parsley.token.Unicode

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
          literals = Set(
            '0', 'b', 't', 'n', 'f', 'r', '"', '\'', '\\'
          )
        ),
        graphicCharacter = Unicode(c => c >= ' '.toInt && !Set('\\', '\'', '"').contains(c))
      )
    )

    private val lexer = Lexer(desc)

    val string = lexer.lexeme.string.ascii
    val integer = lexer.lexeme.integer.decimal32
    val identifier = lexer.lexeme.names.identifier
    val implicits = lexer.lexeme.symbol.implicits

    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}

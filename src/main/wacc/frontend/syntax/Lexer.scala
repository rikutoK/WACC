package wacc.frontend.syntax

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.Basic
import parsley.token.descriptions.*
import parsley.token.errors.ErrorConfig
import parsley.token.errors.{LabelAndReason}

val errConfig = new ErrorConfig {
    override def labelSymbol = Map(
      "done" -> LabelAndReason("'done' signifies the end of a while body", "'done'"),
      "else" -> LabelAndReason("every if statement requires an 'else'", "'else'"),
      "fi" -> LabelAndReason("'fi' signifies the end of a conditional", "'fi'"),
      ";" -> LabelAndReason("';' chains two statements together", "';'"),
      "[" -> LabelAndReason("arrays begin with '['", "'['"),
      "(" -> LabelAndReason("function calls start with '('", "'('"),
      ")" -> LabelAndReason("brackets should be closed", "')'"),
      "]" -> LabelAndReason("arrays are closed with ']'", "']'"),
      "=" -> LabelAndReason("invalid assignment or variable declaration", "'='"),
      "end" -> LabelAndReason("'end' signifies the end of a block or function", "'end'"),
      "is" -> LabelAndReason("'is' signifies the start of a function", "'is'"),
      "then" -> LabelAndReason("conditionals follow 'if' e 'then' s1 'else' s2 'fi'", "'then'"),
      "do" -> LabelAndReason("while loops follow 'while' e 'do' s 'done'", "'do'")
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
          "chr",
          "import",
          "public",
          "lexer"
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

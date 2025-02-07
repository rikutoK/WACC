package wacc

import org.scalatest.funspec.AnyFunSpec

import wacc.syntax.parser
import wacc.syntax._

import parsley.Success

import cats.data.NonEmptyList

class Parse extends AnyFunSpec {
    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    implicit def toStmts[T](list: NonEmptyList[((Int, Int)) => T]): NonEmptyList[T] =
        list.map(insertPos)
    implicit def toStmts[T](list: List[((Int, Int)) => T]): List[T] = list.map(insertPos)

    it("int type parses correctly") {
        val _parser = parser.parse("""
                                    begin
                                        int x = +5
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList(
                    VarDeclaration(
                        IntT(),
                        Id("x"),
                        IntL(5)
                    ),
                    List()
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("string type parses correctly") {
        val _parser = parser.parse("""
                                    begin
                                        string x = "test"
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList(
                    VarDeclaration(
                        StringT(),
                        Id("x"),
                        StringL("test")
                    ),
                    List()
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("bool type parses correctly") {
        val _parser = parser.parse("""
                                    begin
                                        bool x = true
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList(
                    VarDeclaration(
                        BoolT(),
                        Id("x"),
                        BoolL(true)
                    ),
                    List()
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("char type parses correctly") {
        val _parser = parser.parse("""
                                    begin
                                        char x = 'A'
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList(
                    VarDeclaration(
                        CharT(),
                        Id("x"),
                        CharL('A')
                    ),
                    List()
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("array type parses correctly") {
        val _parser = parser.parse("""
                                    begin
                                        int[] x = [1, 2, 3, 4, 5]
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList(
                    VarDeclaration(
                        ArrayT(
                            IntT()
                        ),
                        Id("x"),
                        ArrayL(
                            List(
                                IntL(1),
                                IntL(2),
                                IntL(3),
                                IntL(4),
                                IntL(5)
                            )
                        )
                    ),
                    List()
                )
            )
        )

        assertResult(expected)(_parser)
    }
}


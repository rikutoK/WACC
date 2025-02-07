package wacc

import org.scalatest.funspec.AnyFunSpec

import wacc.syntax.parser
import wacc.syntax._

import parsley.Success
import parsley.Failure

import cats.data.NonEmptyList

class Parse extends AnyFunSpec {
    implicit def insertPos[T](f: ((Int, Int)) => T): T = f((0, 0))
    implicit def toStmts[T](list: NonEmptyList[((Int, Int)) => T]): NonEmptyList[T] =
        list.map(insertPos)
    implicit def toStmts[T](list: List[((Int, Int)) => T]): List[T] = list.map(insertPos)

    it("positive int type") {
        val _parser = parser.parse("""
                                    begin
                                        int x = +5
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        IntT(),
                        Id("x"),
                        IntL(5)
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("negative int type") {
        val _parser = parser.parse("""
                                    begin
                                        int x = -5
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        IntT(),
                        Id("x"),
                        IntL(-5)
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("string type") {
        val _parser = parser.parse("""
                                    begin
                                        string x = "test"
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        StringT(),
                        Id("x"),
                        StringL("test")
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("bool type") {
        val _parser = parser.parse("""
                                    begin
                                        bool x = true
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        BoolT(),
                        Id("x"),
                        BoolL(true)
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("char type") {
        val _parser = parser.parse("""
                                    begin
                                        char x = 'A'
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        CharT(),
                        Id("x"),
                        CharL('A')
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("escape characters are valid") {
        val _parser = parser.parse("""
                                    begin
                                        char x = '\b'
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        CharT(),
                        Id("x"),
                        CharL('\b')
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("fails on invalid chars") {
        val _parser = parser.parse("""
                                    begin
                                        char x = '\'
                                    end
                                    """)

        assert(_parser match {
            case Failure(_: SyntaxError) => true
            case _ => false
        })
    }

    it("array type") {
        val _parser = parser.parse("""
                                    begin
                                        int[] x = [1, 2, 3, 4, 5]
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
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
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("pair literal") {
        val _parser = parser.parse("""
                                    begin
                                        pair(int, int) x = null
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        PairT(IntT(), IntT()),
                        Id("x"),
                        NullPair()
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("pair type with base types") {
        val _parser = parser.parse("""
                                    begin
                                        pair(int, int) x = newpair (5, 5)
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        PairT(IntT(), IntT()),
                        Id("x"),
                        PairL(IntL(5), IntL(5))
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("pair type with erased pair") {
        val _parser = parser.parse("""
                                    begin
                                        pair(int, int) x = newpair (5, 5);
                                        pair(int, pair) y = newpair (5, x)
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        PairT(IntT(), IntT()),
                        Id("x"),
                        PairL(IntL(5), IntL(5))
                    ),
                    VarDeclaration(
                        PairT(IntT(), ErasedPairT()),
                        Id("y"),
                        PairL(IntL(5), Id("x"))
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("pair type with pair array") {
        val _parser = parser.parse("""
                                    begin
                                        pair(int, int) x = newpair(1, 1);
                                        pair(int, int) y = newpair(2, 2);
                                        pair(int, int)[] z = [x, y];
                                        pair(int, pair(int, int)[]) a = newpair(5, z)
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        PairT(IntT(), IntT()),
                        Id("x"),
                        PairL(IntL(1), IntL(1))
                    ),
                    VarDeclaration(
                        PairT(IntT(), IntT()),
                        Id("y"),
                        PairL(IntL(2), IntL(2))
                    ),
                    VarDeclaration(
                        ArrayT(PairT(IntT(), IntT())),
                        Id("z"),
                        ArrayL(
                            List(
                                Id("x"),
                                Id("y")
                            )
                        )
                    ),
                    VarDeclaration(
                        PairT(IntT(), ArrayT(PairT(IntT(), IntT()))),
                        Id("a"),
                        PairL(IntL(5), Id("z"))
                    )
                )
            )
        )

        assertResult(expected)(_parser)
    }

    it("function fails without returning block") {
        val _parser = parser.parse("""
                                    begin
                                        int x() is
                                            print 5
                                        end

                                        int y = call x()
                                    end
                                    """)

        assert(_parser match {
            case Failure(_: SyntaxError) => true
            case _ => false
        })
    }

    it("brackets change order of operations") {
        val _parser = parser.parse("""
                                    begin
                                        int x = 5 * 5 + 3
                                        int y = 5 * (5 + 3)
                                    end
                                    """)

        val expected: Success[Program] = Success(
            Program(
                List(),
                NonEmptyList.of(
                    VarDeclaration(
                        IntT(),
                        Id("x"),
                        Add(Mul(IntL(5), IntL(5)), IntL(3))
                    ),
                    VarDeclaration(
                        IntT(),
                        Id("y"),
                        Mul(IntL(5), Add(IntL(5), IntL(3)))
                    )
                )
            )
        )
    }
}


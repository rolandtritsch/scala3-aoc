package aoc2025.day06

import aoc2025.util.AocError
import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example = """123 328  51 64
                          | 45 64  387 23
                          |  6 98  215 314
                          |*   +   *   +""".stripMargin

  private val tiny = """12 3
                       | 4 5
                       |+  *""".stripMargin

  private val tinyWorksheet = Worksheet(problems =
    Seq(
      Problem(cells = Seq(Seq(Some(1), Some(2)), Seq(None, Some(4))), operator = Operator.Add),
      Problem(cells = Seq(Seq(Some(3)), Seq(Some(5))), operator = Operator.Multiply),
    )
  )

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse - tiny worksheet"):
      assertTrue(parse("sample", tiny) == Right(tinyWorksheet))
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.problems.length) == Right(4))
    ,
    test("parse - missing operator row"):
      assertTrue(
        parse("sample", "123 45\n") == Left(
          AocError.ParseError("sample", "expected at least one number row above an operator row")
        )
      )
    ,
    test("parse - blank row between numbers and operator"):
      assertTrue(
        parse("sample", "12 3\n\n 4 5\n+  *") ==
          Left(AocError.ParseError("sample", "line 2: unexpected blank worksheet row"))
      )
    ,
    test("parse - invalid number character"):
      assertTrue(
        parse("sample", "12 x\n 4 5\n+  *") ==
          Left(AocError.ParseError("sample", "line 1, column 4: invalid worksheet character 'x'"))
      )
    ,
    test("parse - invalid operator"):
      assertTrue(
        parse("sample", "12 3\n 4 5\n+  ?") ==
          Left(AocError.ParseError("sample", "operator line, column 4: invalid operator '?'"))
      )
    ,
    test("parse - two operators in one problem"):
      assertTrue(
        parse("sample", "12\n34\n++") == Left(
          AocError.ParseError("sample", "problem 1: expected one operator in columns 1-2, found 2")
        )
      )
    ,
    test("parse - row with non-contiguous digits"):
      assertTrue(
        parse("sample", "1 3\n222\n+  ") == Left(
          AocError
            .ParseError("sample", "problem 1: row 1 does not hold one contiguous run of digits")
        )
      )
    ,
    test("parse - column without digits"):
      assertTrue(
        parse("sample", "12\n34\n  +") == Left(
          AocError
            .ParseError("sample", "problem 1: column 3 does not hold one contiguous run of digits")
        )
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day06.txt").map(worksheet => assertTrue(worksheet.problems.length == 1000))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day06-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day06-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - tiny worksheet"):
      assertTrue(part1(tinyWorksheet) == 31L)
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(4277556L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day06.txt").map(worksheet => assertTrue(part1(worksheet) == 6378679666679L))
    ,
    test("part2 - tiny worksheet"):
      assertTrue(part2(tinyWorksheet) == 60L)
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(3263827L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day06.txt").map(worksheet => assertTrue(part2(worksheet) == 11494432585168L)),
  )
  end spec

end Day06Test

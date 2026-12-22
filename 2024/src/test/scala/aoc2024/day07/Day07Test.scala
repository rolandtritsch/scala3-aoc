package aoc2024.day07

import aoc2024.util.AocError
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example = """190: 10 19
                          |3267: 81 40 27
                          |83: 17 5
                          |156: 15 6
                          |7290: 6 8 6 15
                          |161011: 16 10 13
                          |192: 17 8 14
                          |21037: 9 7 18 13
                          |292: 11 6 16 20""".stripMargin

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse - official example"):
      assertTrue(
        parse("sample", example) == Right(Seq(
          CalibrationEquation(190L, Seq(10L, 19L)),
          CalibrationEquation(3267L, Seq(81L, 40L, 27L)),
          CalibrationEquation(83L, Seq(17L, 5L)),
          CalibrationEquation(156L, Seq(15L, 6L)),
          CalibrationEquation(7290L, Seq(6L, 8L, 6L, 15L)),
          CalibrationEquation(161011L, Seq(16L, 10L, 13L)),
          CalibrationEquation(192L, Seq(17L, 8L, 14L)),
          CalibrationEquation(21037L, Seq(9L, 7L, 18L, 13L)),
          CalibrationEquation(292L, Seq(11L, 6L, 16L, 20L)),
        ))
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one equation"))
      )
    ,
    test("parse - blank lines and extra whitespace are ignored"):
      assertTrue(
        parse("sample", "\n  1: 2 3  \n\n 4: 5 6\n") ==
          Right(Seq(CalibrationEquation(1L, Seq(2L, 3L)), CalibrationEquation(4L, Seq(5L, 6L))))
      )
    ,
    test("parse - missing colon"):
      assertTrue(
        parse("sample", "190 10 19") == Left(
          AocError.ParseError("sample", "line 1: expected '<test value>: <operand> <operand> ...'")
        )
      )
    ,
    test("parse - extra colon"):
      assertTrue(
        parse("sample", "190: 10: 19") == Left(
          AocError.ParseError("sample", "line 1: expected '<test value>: <operand> <operand> ...'")
        )
      )
    ,
    test("parse - invalid operand"):
      assertTrue(
        parse("sample", "190: 10 abc") ==
          Left(AocError.ParseError("sample", "line 1: invalid operand 2 'abc'"))
      )
    ,
    test("parse - invalid test value"):
      assertTrue(
        parse("sample", "nope: 10 19") ==
          Left(AocError.ParseError("sample", "line 1: invalid test value 'nope'"))
      )
    ,
    test("parse - non-positive operand"):
      assertTrue(
        parse("sample", "190: 10 0") ==
          Left(AocError.ParseError("sample", "line 1: operand 2 '0' must be positive"))
      )
    ,
    test("parse - out-of-range test value"):
      assertTrue(
        parse("sample", "99999999999999999999: 10 19") == Left(
          AocError.ParseError("sample", "line 1: test value '99999999999999999999' is out of range")
        )
      )
    ,
    test("parse - too few operands"):
      assertTrue(
        parse("sample", "190: 10") ==
          Left(AocError.ParseError("sample", "line 1: expected at least two operands, found 1"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day07.txt").map(equations =>
        assertTrue(
          equations.length == 850,
          equations.forall(equation => equation.operands.length >= 2),
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day07-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day07-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(3749L))
    ,
    test("part1 - single satisfiable equation"):
      assertTrue(parse("sample", "190: 10 19").map(part1) == Right(190L))
    ,
    test("part1 - single unsatisfiable equation"):
      assertTrue(parse("sample", "83: 17 5").map(part1) == Right(0L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day07.txt").map(equations => assertTrue(part1(equations) == 28730327770375L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(11387L))
    ,
    test("part2 - single concatenation"):
      assertTrue(parse("sample", "156: 15 6").map(part2) == Right(156L))
    ,
    test("part2 - concatenation followed by addition"):
      assertTrue(parse("sample", "192: 17 8 14").map(part2) == Right(192L))
    ,
    test("part2 - single unsatisfiable equation"):
      assertTrue(parse("sample", "83: 17 5").map(part2) == Right(0L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day07.txt")
        .map(equations => assertTrue(part2(equations) == 424977609625985L)),
  )
  end spec

end Day07Test

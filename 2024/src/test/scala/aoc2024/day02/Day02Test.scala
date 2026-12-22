package aoc2024.day02

import aoc2024.util.AocError
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example = """7 6 4 2 1
                          |1 2 7 8 9
                          |9 7 6 2 1
                          |1 3 2 4 5
                          |8 6 4 4 1
                          |1 3 6 7 9""".stripMargin

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse - official example"):
      assertTrue(
        parse("sample", example) == Right(Seq(
          Report(Seq(7, 6, 4, 2, 1)),
          Report(Seq(1, 2, 7, 8, 9)),
          Report(Seq(9, 7, 6, 2, 1)),
          Report(Seq(1, 3, 2, 4, 5)),
          Report(Seq(8, 6, 4, 4, 1)),
          Report(Seq(1, 3, 6, 7, 9)),
        ))
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one report"))
      )
    ,
    test("parse - blank lines and extra whitespace are ignored"):
      assertTrue(
        parse("sample", "\n  1   2  \n\n 4 5\n") == Right(Seq(Report(Seq(1, 2)), Report(Seq(4, 5))))
      )
    ,
    test("parse - invalid level"):
      assertTrue(
        parse("sample", "1 nope 3") ==
          Left(AocError.ParseError("sample", "line 1: invalid level 'nope' at column 2"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day02.txt").map(reports =>
        assertTrue(reports.nonEmpty, reports.forall(report => report.levels.length >= 2))
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day02-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day02-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(2))
    ,
    test("part1 - real input"):
      readFile("inputs/Day02.txt").map(reports => assertTrue(part1(reports) == 585))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(4))
    ,
    test("part2 - real input"):
      readFile("inputs/Day02.txt").map(reports => assertTrue(part2(reports) == 626)),
  )
  end spec

end Day02Test

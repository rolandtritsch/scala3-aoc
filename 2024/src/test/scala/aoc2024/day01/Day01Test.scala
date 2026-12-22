package aoc2024.day01

import aoc2024.util.AocError
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example = """3   4
                          |4   3
                          |2   5
                          |1   3
                          |3   9
                          |3   3""".stripMargin

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse - official example"):
      assertTrue(
        parse("sample", example) ==
          Right(LocationLists(Seq(3, 4, 2, 1, 3, 3), Seq(4, 3, 5, 3, 9, 3)))
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one location pair"))
      )
    ,
    test("parse - wrong field count"):
      assertTrue(
        parse("sample", "3 4 5") ==
          Left(AocError.ParseError("sample", "line 1: expected two location IDs, found 3"))
      )
    ,
    test("parse - invalid location ID"):
      assertTrue(
        parse("sample", "3 nope") ==
          Left(AocError.ParseError("sample", "line 1: invalid location ID 'nope'"))
      )
    ,
    test("parse - negative location ID"):
      assertTrue(
        parse("sample", "-1 4") ==
          Left(AocError.ParseError("sample", "line 1: invalid location ID '-1'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day01.txt")
        .map(lists => assertTrue(lists.left.length == 1000, lists.right.length == 1000))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day01-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day01-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(11L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day01.txt").map(lists => assertTrue(part1(lists) == 2057374L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(31L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day01.txt").map(lists => assertTrue(part2(lists) == 23177084L)),
  )
  end spec

end Day01Test

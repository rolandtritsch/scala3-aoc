package aoc2025.day05

import aoc2025.util.AocError
import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = """3-5
                          |10-14
                          |16-20
                          |12-18
                          |
                          |1
                          |5
                          |8
                          |11
                          |17
                          |32""".stripMargin

  private val exampleDatabase = Database(
    ranges = Seq(
      IngredientRange(3, 5),
      IngredientRange(10, 14),
      IngredientRange(16, 20),
      IngredientRange(12, 18),
    ),
    available = Seq(1, 5, 8, 11, 17, 32),
  )

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleDatabase))
    ,
    test("parse - missing blank line"):
      assertTrue(
        parse("sample", "3-5\n1\n") == Left(
          AocError
            .ParseError("sample", "expected a blank line separating ranges from available IDs")
        )
      )
    ,
    test("parse - reversed range"):
      assertTrue(
        parse("sample", "5-3\n\n1\n") ==
          Left(AocError.ParseError("sample", "line 1: range start 5 exceeds end 3"))
      )
    ,
    test("parse - invalid range format"):
      assertTrue(
        parse("sample", "3-5-7\n\n1\n") ==
          Left(AocError.ParseError("sample", "line 1: expected range 'start-end' in '3-5-7'"))
      )
    ,
    test("parse - invalid ingredient ID"):
      assertTrue(
        parse("sample", "3-5\n\nabc\n") ==
          Left(AocError.ParseError("sample", "line 3: invalid ingredient ID 'abc'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day05.txt").map(database =>
        assertTrue(database.ranges.length == 182, database.available.length == 1000)
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day05-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day05-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(3L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day05.txt").map(database => assertTrue(part1(database) == 848L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(14L))
    ,
    test("part2 - overlapping and separate ranges"):
      assertTrue(parse("sample", "3-5\n4-10\n20-20\n\n1\n").map(part2) == Right(9L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day05.txt").map(database => assertTrue(part2(database) == 334714395325710L)),
  )
  end spec

end Day05Test

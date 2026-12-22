package aoc2025.day02

import aoc2025.util.AocError
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example = """11-22,95-115,998-1012,1188511880-1188511890,222220-222224,
                          |1698522-1698528,446443-446449,38593856-38593862,565653-565659,
                          |824824821-824824827,2121212118-2121212124""".stripMargin

  private val exampleRanges = Seq(
    IdRange(11, 22),
    IdRange(95, 115),
    IdRange(998, 1012),
    IdRange(1188511880, 1188511890),
    IdRange(222220, 222224),
    IdRange(1698522, 1698528),
    IdRange(446443, 446449),
    IdRange(38593856, 38593862),
    IdRange(565653, 565659),
    IdRange(824824821, 824824827),
    IdRange(2121212118, 2121212124),
  )

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleRanges))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one product ID range"))
      )
    ,
    test("parse - reversed range"):
      assertTrue(
        parse("sample", "11-22,30-20") ==
          Left(AocError.ParseError("sample", "range 2: start 30 exceeds end 20"))
      )
    ,
    test("parse - invalid range format"):
      assertTrue(
        parse("sample", "11-22-33") ==
          Left(AocError.ParseError("sample", "range 1: expected 'start-end' in '11-22-33'"))
      )
    ,
    test("parse - invalid product ID"):
      assertTrue(
        parse("sample", "11-abc") ==
          Left(AocError.ParseError("sample", "range 1: invalid product ID 'abc'"))
      )
    ,
    test("parse - leading zero rejected"):
      assertTrue(
        parse("sample", "010-20") ==
          Left(AocError.ParseError("sample", "range 1: invalid product ID '010'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day02.txt").map(ranges =>
        assertTrue(
          ranges.length == 34,
          ranges.headOption == Some(IdRange(7777742220L, 7777814718L)),
        )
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
      assertTrue(parse("sample", example).map(part1) == Right(1227775554L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day02.txt").map(ranges => assertTrue(part1(ranges) == 44487518055L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(4174379265L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day02.txt").map(ranges => assertTrue(part2(ranges) == 53481866137L)),
  )
  end spec

end Day02Test

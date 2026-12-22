package aoc2024.day09

import aoc2024.util.AocError
import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example = "2333133121414131402"

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse - example disk map"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.segments.length) == Right(19),
        parsed.map(_.segments.headOption) == Right(Some(Segment.FileSpan(0, 2))),
        parsed.map(_.segments.lift(1)) == Right(Some(Segment.FreeSpan(3))),
        parsed.map(_.segments.lastOption) == Right(Some(Segment.FileSpan(9, 2))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(1928))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a disk map line"))
      )
    ,
    test("parse - multiple lines"):
      assertTrue(
        parse("sample", "123\n456") ==
          Left(AocError.ParseError("sample", "line 1: expected a single disk map line"))
      )
    ,
    test("parse - invalid digit"):
      assertTrue(
        parse("sample", "12x") ==
          Left(AocError.ParseError("sample", "line 1: invalid disk digit 'x' at column 3"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day09.txt").map(disk => assertTrue(disk.segments.length > 0))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day09-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day09-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(1928))
    ,
    test("part1 - smaller example"):
      assertTrue(parse("sample", "12345").map(part1) == Right(60))
    ,
    test("part1 - odd length map without trailing free space"):
      assertTrue(parse("sample", "12").map(part1) == Right(0))
    ,
    test("part1 - real input"):
      readFile("inputs/Day09.txt").map(disk => assertTrue(part1(disk) == 6432869891895L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(2858))
    ,
    test("part2 - file moves into an earlier free span"):
      assertTrue(parse("sample", "131").map(part2) == Right(1))
    ,
    test("part2 - whole files left in place when no span fits"):
      assertTrue(parse("sample", "12345").map(part2) == Right(132))
    ,
    test("part2 - real input"):
      readFile("inputs/Day09.txt").map(disk => assertTrue(part2(disk) == 6467290479134L)),
  )
  end spec

end Day09Test

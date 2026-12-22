package aoc2024.day08

import aoc2024.util.AocError
import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example = """............
                          |........0...
                          |.....0......
                          |.......0....
                          |....0.......
                          |......A.....
                          |............
                          |............
                          |........A...
                          |.........A..
                          |............
                          |............""".stripMargin

  private val pairExample = """..........
                              |..........
                              |..........
                              |....a.....
                              |..........
                              |.....a....
                              |..........
                              |..........
                              |..........
                              |..........""".stripMargin

  private val loneAntenna = """A.
                              |..""".stripMargin

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse - example map"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(map => (map.rows, map.cols)) == Right((12, 12)),
        parsed.map(_.antennas.length) == Right(7),
        parsed.map(_.antennas.head) == Right(Antenna(Position(1, 8), Frequency.fromChar('0').get)),
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "...\n..") ==
          Left(AocError.ParseError("sample", "line 2: row width 2 does not match 3"))
      )
    ,
    test("parse - empty row"):
      assertTrue(
        parse("sample", "\n...") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - invalid map character"):
      assertTrue(
        parse("sample", ".#.") ==
          Left(AocError.ParseError("sample", "line 1: invalid map character '#' at column 2"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day08.txt")
        .map(map => assertTrue((map.rows, map.cols) == (50, 50), map.antennas.nonEmpty))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day08-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day08-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(14))
    ,
    test("part1 - single pair"):
      assertTrue(parse("sample", pairExample).map(part1) == Right(2))
    ,
    test("part1 - lone antenna creates no antinode"):
      assertTrue(parse("sample", loneAntenna).map(part1) == Right(0))
    ,
    test("part1 - real input"):
      readFile("inputs/Day08.txt").map(map => assertTrue(part1(map) == 228))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(34))
    ,
    test("part2 - lone antenna creates no antinode"):
      assertTrue(parse("sample", loneAntenna).map(part2) == Right(0))
    ,
    test("part2 - fills the grid positions between antennas"):
      assertTrue(parse("sample", "a.a\n...\n...").map(part2) == Right(3))
    ,
    test("part2 - real input"):
      readFile("inputs/Day08.txt").map(map => assertTrue(part2(map) == 766)),
  )
  end spec

end Day08Test

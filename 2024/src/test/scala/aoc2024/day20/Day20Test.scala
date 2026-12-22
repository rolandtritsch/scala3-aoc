package aoc2024.day20

import aoc2024.util.AocError
import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val example = """###############
                          |#...#...#.....#
                          |#.#.#.#.#.###.#
                          |#S#...#.#.#...#
                          |#######.#.#.###
                          |#######.#.#...#
                          |#######.#.###.#
                          |###..E#...#...#
                          |###.#######.###
                          |#...###...#...#
                          |#.#####.#.###.#
                          |#.#...#.#.#...#
                          |#.#.#.#.#.#.###
                          |#...#...#...###
                          |###############""".stripMargin

  /** A corridor whose wall splits two lanes joined only at the bottom row. */
  private def corridor(height: Int): String =
    val lanes = Seq.fill(height - 2)(".#.")
    (Seq("S#E") ++ lanes ++ Seq("...")).mkString("\n")

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse - example racetrack"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.cells.length) == Right(15),
        parsed.map(_.cells.headOption.map(_.length)) == Right(Some(15)),
        parsed.map(_.start) == Right(Position(3, 1)),
        parsed.map(_.end) == Right(Position(7, 5)),
        parsed.map(racetrack => isTrack(racetrack, racetrack.start)) == Right(true),
        parsed.map(racetrack => isTrack(racetrack, Position(0, 0))) == Right(false),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(0))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - empty map row"):
      assertTrue(
        parse("sample", "\n") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "S#\n#E#") ==
          Left(AocError.ParseError("sample", "line 2: row width 3 does not match 2"))
      )
    ,
    test("parse - invalid map character"):
      assertTrue(
        parse("sample", "#Sx\n#.E") ==
          Left(AocError.ParseError("sample", "line 1: invalid map character 'x' at column 3"))
      )
    ,
    test("parse - missing start"):
      assertTrue(
        parse("sample", "###\n#.E") == Left(AocError.ParseError("sample", "expected a start 'S'"))
      )
    ,
    test("parse - missing end"):
      assertTrue(
        parse("sample", "#S#\n#..") == Left(AocError.ParseError("sample", "expected an end 'E'"))
      )
    ,
    test("parse - duplicate start"):
      assertTrue(
        parse("sample", "S.S\n#E#") ==
          Left(AocError.ParseError("sample", "expected exactly one start 'S' and one end 'E'"))
      )
    ,
    test("parse - disconnected end"):
      assertTrue(
        parse("sample", "S#.\n###\n.#E") ==
          Left(AocError.ValidationError("sample: expected a track path from start to end"))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(0))
    ,
    test("part1 - corridor below threshold"):
      assertTrue(parse("sample", corridor(50)).map(part1) == Right(0))
    ,
    test("part1 - corridor exactly at threshold"):
      assertTrue(parse("sample", corridor(51)).map(part1) == Right(1))
    ,
    test("part1 - corridor above threshold"):
      assertTrue(parse("sample", corridor(52)).map(part1) == Right(2))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(0))
    ,
    test("part2 - corridor below threshold"):
      assertTrue(parse("sample", corridor(50)).map(part2) == Right(0))
    ,
    test("part2 - corridor at threshold"):
      assertTrue(parse("sample", corridor(51)).map(part2) == Right(1))
    ,
    test("readFile - real input"):
      readFile("inputs/Day20.txt").map(racetrack =>
        assertTrue(
          racetrack.cells.length == 141,
          racetrack.cells.headOption.map(_.length) == Some(141),
          part1(racetrack) == 1378,
          part2(racetrack) == 975379,
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day20-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day20-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day20Test

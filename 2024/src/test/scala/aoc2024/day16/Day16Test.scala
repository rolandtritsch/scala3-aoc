package aoc2024.day16

import aoc2024.util.AocError
import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val firstExample = """###############
                               |#.......#....E#
                               |#.#.###.#.###.#
                               |#.....#.#...#.#
                               |#.###.#####.#.#
                               |#.#.#.......#.#
                               |#.#.#####.###.#
                               |#...........#.#
                               |###.#.#####.#.#
                               |#...#.....#.#.#
                               |#.#.#.###.#.#.#
                               |#.....#...#.#.#
                               |#.###.#.#.#.#.#
                               |#S..#.....#...#
                               |###############""".stripMargin

  private val secondExample = """#################
                                |#...#...#...#..E#
                                |#.#.#.#.#.#.#.#.#
                                |#.#.#.#...#...#.#
                                |#.#.#.#.###.#.#.#
                                |#...#.#.#.....#.#
                                |#.#.#.#.#.#####.#
                                |#.#...#.#.#.....#
                                |#.#.#####.#.###.#
                                |#.#.#.......#...#
                                |#.#.###.#####.###
                                |#.#.#...#.....#.#
                                |#.#.#.#####.###.#
                                |#.#.#.........#.#
                                |#.#.#.#########.#
                                |#S#.............#
                                |#################""".stripMargin

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse - official first example"):
      val parsed = parse("sample", firstExample)
      assertTrue(
        parsed.map(_.width) == Right(15),
        parsed.map(_.height) == Right(15),
        parsed.map(_.start) == Right(Position(13, 1)),
        parsed.map(_.end) == Right(Position(1, 13)),
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - empty map row"):
      assertTrue(
        parse("sample", "\nS") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "####\n#S#\n") ==
          Left(AocError.ParseError("sample", "line 2: row width 3 does not match 4"))
      )
    ,
    test("parse - invalid map character"):
      assertTrue(
        parse("sample", "###\n#Sx\n###") ==
          Left(AocError.ParseError("sample", "line 2: invalid map character 'x' at column 3"))
      )
    ,
    test("parse - missing start"):
      assertTrue(
        parse("sample", "###\n#.#\n###") ==
          Left(AocError.ParseError("sample", "expected a start 'S'"))
      )
    ,
    test("parse - missing end"):
      assertTrue(
        parse("sample", "###\n#S#\n###") ==
          Left(AocError.ParseError("sample", "expected an end 'E'"))
      )
    ,
    test("parse - duplicate start"):
      assertTrue(
        parse("sample", "#####\n#SSE#\n#####") ==
          Left(AocError.ParseError("sample", "expected exactly one start 'S' and one end 'E'"))
      )
    ,
    test("parse - blocked path"):
      assertTrue(
        parse("sample", "#####\n#S#E#\n#####") ==
          Left(AocError.ParseError("sample", "no open path from S to E"))
      )
    ,
    test("part1 - official first example"):
      assertTrue(parse("sample", firstExample).map(part1) == Right(Some(7036)))
    ,
    test("part1 - official second example"):
      assertTrue(parse("sample", secondExample).map(part1) == Right(Some(11048)))
    ,
    test("part1 - straight line"):
      assertTrue(parse("sample", "#####\n#S.E#\n#####").map(part1) == Right(Some(2)))
    ,
    test("part1 - must turn toward the end"):
      assertTrue(parse("sample", "#####\n###E#\n#S..#\n#####").map(part1) == Right(Some(1003)))
    ,
    test("part2 - official first example"):
      assertTrue(parse("sample", firstExample).map(part2) == Right(Some(45)))
    ,
    test("part2 - official second example"):
      assertTrue(parse("sample", secondExample).map(part2) == Right(Some(64)))
    ,
    test("part2 - straight line"):
      assertTrue(parse("sample", "#####\n#S.E#\n#####").map(part2) == Right(Some(3)))
    ,
    test("part2 - must turn toward the end"):
      assertTrue(parse("sample", "#####\n###E#\n#S..#\n#####").map(part2) == Right(Some(4)))
    ,
    test("readFile - real input"):
      readFile("inputs/Day16.txt")
        .map(maze => assertTrue(maze.width == 141, maze.height == 141, part1(maze) == Some(78428)))
    ,
    test("readFile - real input part2"):
      readFile("inputs/Day16.txt").map(maze => assertTrue(part2(maze) == Some(463)))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day16-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day16-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day16Test

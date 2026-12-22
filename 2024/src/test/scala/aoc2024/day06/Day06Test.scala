package aoc2024.day06

import aoc2024.util.AocError
import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example = """....#.....
                          |.........#
                          |..........
                          |..#.......
                          |.......#..
                          |..........
                          |.#..^.....
                          |........#.
                          |#.........
                          |......#...""".stripMargin

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse - example map"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.cells.length) == Right(10),
        parsed.map(_.cells.headOption.map(_.length)) == Right(Some(10)),
        parsed.map(_.guard) == Right(Guard(Position(6, 4), Direction.Up)),
        parsed.map(lab => isOpen(lab, lab.guard.position)) == Right(true),
        parsed.map(lab => isOpen(lab, Position(0, 4))) == Right(false),
        parsed.map(lab => inBounds(lab, Position(0, 0))) == Right(true),
        parsed.map(lab => inBounds(lab, Position(10, 0))) == Right(false),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(41))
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
        parse("sample", "^#\n##.") ==
          Left(AocError.ParseError("sample", "line 2: row width 3 does not match 2"))
      )
    ,
    test("parse - invalid map character"):
      assertTrue(
        parse("sample", ".^x\n..#") ==
          Left(AocError.ParseError("sample", "line 1: invalid map character 'x' at column 3"))
      )
    ,
    test("parse - missing guard"):
      assertTrue(
        parse("sample", ".#\n..") == Left(AocError.ParseError("sample", "expected a guard marker"))
      )
    ,
    test("parse - duplicate guard"):
      assertTrue(
        parse("sample", "^.>\n###") ==
          Left(AocError.ParseError("sample", "expected exactly one guard marker"))
      )
    ,
    test("turnRight - cycles through directions"):
      assertTrue(
        turnRight(Direction.Up) == Direction.Right,
        turnRight(Direction.Right) == Direction.Down,
        turnRight(Direction.Down) == Direction.Left,
        turnRight(Direction.Left) == Direction.Up,
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(41))
    ,
    test("part1 - turns at an obstacle before exiting"):
      assertTrue(parse("sample", ".^#\n###").map(part1) == Right(1))
    ,
    test("part1 - exits immediately from a one-cell map"):
      assertTrue(parse("sample", "v").map(part1) == Right(1))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(6))
    ,
    test("part2 - a lone guard exiting can never be trapped"):
      assertTrue(parse("sample", "^").map(part2) == Right(0))
    ,
    test("part2 - blocking the only escape path closes a square loop"):
      val loopMap = ".#..\n.<.#\n#...\n..#."
      assertTrue(
        parse("sample", loopMap).map(part1) == Right(2),
        parse("sample", loopMap).map(part2) == Right(1),
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day06.txt").map(lab =>
        assertTrue(
          lab.cells.length == 130,
          lab.cells.headOption.map(_.length) == Some(130),
          part1(lab) == 5531,
          part2(lab) == 2165,
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day06-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day06-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day06Test

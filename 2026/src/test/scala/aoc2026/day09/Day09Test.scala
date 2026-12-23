package aoc2026.day09

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val tinyExample = "F-7\n|#|\nL-J"

  private val sixBySix = """...#..
                           |......
                           |F...F.
                           |L..7..
                           |......
                           |...#..""".stripMargin

  private val tenByTen = """..........
                           |.|.F..|...
                           |..|....-..
                           |...L.F-..J
                           |L...#...-.
                           |.....-...|
                           |..7#L..|..
                           ||.........
                           |..||..-.-.
                           |..........""".stripMargin

  private val tinyBoard = Board(Vector(
    Vector(
      Cell.Trace(TraceShape.CornerDownRight),
      Cell.Trace(TraceShape.Horizontal),
      Cell.Trace(TraceShape.CornerDownLeft),
    ),
    Vector(Cell.Trace(TraceShape.Vertical), Cell.Obstruction, Cell.Trace(TraceShape.Vertical)),
    Vector(
      Cell.Trace(TraceShape.CornerUpRight),
      Cell.Trace(TraceShape.Horizontal),
      Cell.Trace(TraceShape.CornerUpLeft),
    ),
  ))

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse - official tiny example"):
      assertTrue(parse("sample", tinyExample) == Right(tinyBoard))
    ,
    test("parse - blank lines are ignored"):
      assertTrue(parse("sample", "\nF-7\n\n|#|\nL-J\n") == Right(tinyBoard))
    ,
    test("parse - ragged rows are rejected"):
      assertTrue(
        parse("sample", "F-\n7") ==
          Left(AocError.ParseError("sample", "board rows must all have the same width"))
      )
    ,
    test("parse - unknown tile is rejected"):
      assertTrue(
        parse("sample", "F?") ==
          Left(AocError.ParseError("sample", "line 1 column 2: unknown tile '?'"))
      )
    ,
    test("parse - empty input is rejected"):
      assertTrue(
        parse("sample", "\n") ==
          Left(AocError.ParseError("sample", "expected at least one board row"))
      )
    ,
    test("part1 - official tiny example"):
      assertTrue(parse("sample", tinyExample).flatMap(part1) == Right(50104L))
    ,
    test("part1 - official six-by-six example"):
      assertTrue(parse("sample", sixBySix).flatMap(part1) == Right(290521L))
    ,
    test("part1 - official ten-by-ten example"):
      assertTrue(parse("sample", tenByTen).flatMap(part1) == Right(1853455L))
    ,
    test("part1 - contradictory board reports a validation error"):
      val result = parse("sample", "F").flatMap(part1) match
        case Left(AocError.ValidationError(message)) => message ==
            "no valid trace shape at row 0, column 0"
        case _ => false
      assertTrue(result)
    ,
    test("readFile - real input"):
      readFile("inputs/Day09.txt")
        .map(board => assertTrue(board.rows.length == 140, board.rows.forall(_.length == 140)))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day09-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day09-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day09.txt").map(board => assertTrue(part1(board) == Right(8116659078L)))
    ,
    test("part2 - official tiny example"):
      assertTrue(parse("sample", tinyExample).flatMap(part2) == Right(50104L))
    ,
    test("part2 - official six-by-six example"):
      assertTrue(parse("sample", sixBySix).flatMap(part2) == Right(662985L))
    ,
    test("part2 - official ten-by-ten example"):
      assertTrue(parse("sample", tenByTen).flatMap(part2) == Right(2663193L))
    ,
    test("part2 - contradictory board reports a validation error"):
      val result = parse("sample", "F").flatMap(part2) match
        case Left(AocError.ValidationError(message)) => message ==
            "no valid trace shape at row 0, column 0"
        case _ => false
      assertTrue(result)
    ,
    test("part2 - real input"):
      readFile("inputs/Day09.txt").map(board => assertTrue(part2(board) == Right(8818499963L))),
  )
  end spec

end Day09Test

package aoc2025.day07

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example = """.......S.......
                          |...............
                          |.......^.......
                          |...............
                          |......^.^......
                          |...............
                          |.....^.^.^.....
                          |...............
                          |....^.^...^....
                          |...............
                          |...^.^...^.^...
                          |...............
                          |..^...^.....^..
                          |...............
                          |.^.^.^.^.^...^.
                          |...............""".stripMargin

  private val tiny = """S..
                       |...
                       |.^.""".stripMargin

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse - tiny manifold"):
      assertTrue(
        parse("sample", tiny) == Right(Manifold(
          Seq(
            Seq(Cell.Start, Cell.Empty, Cell.Empty),
            Seq(Cell.Empty, Cell.Empty, Cell.Empty),
            Seq(Cell.Empty, Cell.Splitter, Cell.Empty),
          ),
          0,
        ))
      )
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.rows.length) == Right(16))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one manifold row"))
      )
    ,
    test("parse - empty interior row"):
      assertTrue(
        parse("sample", "S..\n\n...") ==
          Left(AocError.ParseError("sample", "line 2: expected 3 columns, got 0"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "S..\n....") ==
          Left(AocError.ParseError("sample", "line 2: expected 3 columns, got 4"))
      )
    ,
    test("parse - invalid character"):
      assertTrue(
        parse("sample", "S.x") ==
          Left(AocError.ParseError("sample", "line 1, column 3: invalid manifold character 'x'"))
      )
    ,
    test("parse - missing start"):
      assertTrue(
        parse("sample", "...") ==
          Left(AocError.ParseError("sample", "expected one start S, found none"))
      )
    ,
    test("parse - too many starts"):
      assertTrue(
        parse("sample", "S.S") ==
          Left(AocError.ParseError("sample", "expected one start S, found 2"))
      )
    ,
    test("parse - start not on first row"):
      assertTrue(
        parse("sample", "...\n.S.") ==
          Left(AocError.ParseError("sample", "line 2: start S must be on the first row"))
      )
    ,
    test("parse - splitter at edge"):
      assertTrue(
        parse("sample", "S^\n..") == Left(
          AocError.ParseError("sample", "line 1, column 2: splitter needs cells on both sides")
        )
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day07.txt").map(manifold => assertTrue(manifold.rows.length == 142))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day07-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day07-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - tiny manifold with start at edge"):
      assertTrue(parse("sample", "S..\n...\n.^.").map(part1) == Right(0L))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(21L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day07.txt").map(manifold => assertTrue(part1(manifold) == 1605L))
    ,
    test("part2 - tiny manifold with start at edge"):
      assertTrue(parse("sample", "S..\n...\n.^.").map(part2) == Right(1L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(40L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day07.txt").map(manifold => assertTrue(part2(manifold) == 29893386035180L)),
  )
  end spec

end Day07Test

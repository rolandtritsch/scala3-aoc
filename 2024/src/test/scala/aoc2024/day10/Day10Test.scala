package aoc2024.day10

import aoc2024.util.AocError
import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val example = """89010123
                          |78121874
                          |87430965
                          |96549874
                          |45678903
                          |32019012
                          |01329801
                          |10456732""".stripMargin

  private val singleTrailhead = """0123
                                  |1234
                                  |8765
                                  |9876""".stripMargin

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse - example map"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.heights.length) == Right(8),
        parsed.map(_.heights.headOption) == Right(Some(Seq(8, 9, 0, 1, 0, 1, 2, 3))),
        parsed.map(map => heightAt(map, Position(0, 0))) == Right(Some(8)),
        parsed.map(map => heightAt(map, Position(7, 7))) == Right(Some(2)),
        parsed.map(map => heightAt(map, Position(8, 0))) == Right(None),
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "012\n12") ==
          Left(AocError.ParseError("sample", "line 2: row width 2 does not match 3"))
      )
    ,
    test("parse - empty row"):
      assertTrue(
        parse("sample", "\n012") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - invalid height"):
      assertTrue(
        parse("sample", "01x2") ==
          Left(AocError.ParseError("sample", "line 1: invalid height 'x' at column 3"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day10.txt").map(map => assertTrue(map.heights.length == 47))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day10-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day10-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official larger example"):
      assertTrue(parse("sample", example).map(part1) == Right(36))
    ,
    test("part1 - single trailhead"):
      assertTrue(parse("sample", singleTrailhead).map(part1) == Right(1))
    ,
    test("part1 - real input"):
      readFile("inputs/Day10.txt").map(map => assertTrue(part1(map) == 607))
    ,
    test("part2 - official larger example"):
      assertTrue(parse("sample", example).map(part2) == Right(81))
    ,
    test("part2 - single trailhead"):
      assertTrue(parse("sample", singleTrailhead).map(part2) == Right(16))
    ,
    test("part2 - real input"):
      readFile("inputs/Day10.txt").map(map => assertTrue(part2(map) == 1384)),
  )
  end spec

end Day10Test

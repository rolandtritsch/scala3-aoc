package aoc2025.day09

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example = """7,1
                          |11,1
                          |11,7
                          |9,7
                          |9,5
                          |2,5
                          |2,3
                          |7,3""".stripMargin

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse - tiny tile"):
      assertTrue(parse("sample", "1,2") == Right(Floor(Seq(Tile(1, 2)))))
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.tiles.length) == Right(8))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one red tile"))
      )
    ,
    test("parse - wrong component count"):
      assertTrue(
        parse("sample", "1,2,3") ==
          Left(AocError.ParseError("sample", "line 1: expected X,Y coordinates, got '1,2,3'"))
      )
    ,
    test("parse - invalid coordinate"):
      assertTrue(
        parse("sample", "1,x") ==
          Left(AocError.ParseError("sample", "line 1: invalid coordinate 'x'"))
      )
    ,
    test("parse - negative coordinate"):
      assertTrue(
        parse("sample", "-1,2") ==
          Left(AocError.ParseError("sample", "line 1: invalid coordinate '-1'"))
      )
    ,
    test("parse - empty coordinate"):
      assertTrue(
        parse("sample", "1,") ==
          Left(AocError.ParseError("sample", "line 1: invalid coordinate ''"))
      )
    ,
    test("parse - out of range coordinate"):
      assertTrue(
        parse("sample", "99999999999,0") ==
          Left(AocError.ParseError("sample", "line 1: coordinate '99999999999' out of range"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day09.txt").map(floor => assertTrue(floor.tiles.length == 496))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day09-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day09-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("largestArea - single tile"):
      assertTrue(largestArea(Seq(Tile(3, 4))) == 0L)
    ,
    test("largestArea - two tiles inclusive area"):
      assertTrue(largestArea(Seq(Tile(2, 5), Tile(11, 1))) == 50L)
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(50L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day09.txt").map(floor => assertTrue(part1(floor) == 4777967538L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).flatMap(part2) == Right(24L))
    ,
    test("part2 - non-orthogonal loop"):
      assertTrue(
        part2(Floor(Seq(Tile(0, 0), Tile(1, 0), Tile(1, 1)))) ==
          Left(AocError.ValidationError("expected adjacent red tiles to share a row or column"))
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day09.txt").map(floor => assertTrue(part2(floor) == Right(1439894345L))),
  )
  end spec

end Day09Test

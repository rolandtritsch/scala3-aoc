package aoc2026.day02

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse - official example"):
      assertTrue(
        parse("sample", "obbvb") == Right(Seq(
          WaypointColor.Orange,
          WaypointColor.Blue,
          WaypointColor.Blue,
          WaypointColor.Violet,
          WaypointColor.Blue,
        ))
      )
    ,
    test("parse - surrounding whitespace is ignored"):
      assertTrue(parse("sample", "  roy \n gb\tv\n").map(_.length) == Right(6))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "   \n") ==
          Left(AocError.ParseError("sample", "expected at least one instruction"))
      )
    ,
    test("parse - unknown color"):
      assertTrue(
        parse("sample", "rbx") ==
          Left(AocError.ParseError("sample", "position 3: unknown color: x"))
      )
    ,
    test("distanceToNext - same color wraps around the pattern"):
      assertTrue(distanceToNext(WaypointColor.Red, WaypointColor.Red) == 6)
    ,
    test("distanceToNext - forward and backward steps"):
      assertTrue(
        distanceToNext(WaypointColor.Red, WaypointColor.Orange) == 1,
        distanceToNext(WaypointColor.Violet, WaypointColor.Blue) == 5,
        distanceToNext(WaypointColor.Blue, WaypointColor.Blue) == 6,
      )
    ,
    test("part1 - official example obbvb"):
      assertTrue(parse("sample", "obbvb").map(part1) == Right(16L))
    ,
    test("part1 - official example roygbv"):
      assertTrue(parse("sample", "roygbv").map(part1) == Right(11L))
    ,
    test("part1 - official example vbgyor"):
      assertTrue(parse("sample", "vbgyor").map(part1) == Right(30L))
    ,
    test("part1 - official example vvvvvv"):
      assertTrue(parse("sample", "vvvvvv").map(part1) == Right(35L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day02.txt").map(program => assertTrue(program.length == 1019))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day02-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day02-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day02.txt").map(program => assertTrue(part1(program) == 3697L))
    ,
    test("part2 - official example rybryb"):
      assertTrue(parse("sample", "rybryb").map(part2) == Right(32L))
    ,
    test("part2 - official example vrvbvg"):
      assertTrue(parse("sample", "vrvbvg").map(part2) == Right(33L))
    ,
    test("part2 - official example groovyyoyo"):
      assertTrue(parse("sample", "groovyyoyo").map(part2) == Right(55L))
    ,
    test("part2 - official example roygbvroygbvroygbv"):
      assertTrue(parse("sample", "roygbvroygbvroygbv").map(part2) == Right(103L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day02.txt").map(program => assertTrue(part2(program) == 6109L)),
  )
  end spec

end Day02Test

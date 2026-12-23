package aoc2026.day10

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val firstRegion = """###################
                              |#@#...#@....#@....#
                              |#.#.#.#.###.#.#####
                              |#...#.#.#.#.#.#...#
                              |#.#####.#.#.#.#.#.#
                              |#....S#...#S#...#S#
                              |###################""".stripMargin

  private val secondRegion = """#########################
                               |#@..#.#@....#@..#.#@....#
                               |#.###.#.#####.#.#.#####.#
                               |#.....#.#...#.#.#.#.#...#
                               |#####.#.#.###.###.#.#.###
                               |#....S#....S#....S#....S#
                               |#########################""".stripMargin

  private val thirdRegion = """#########################
                              |#@..#...#@....#.#@......#
                              |#.#.#.#.#.#####.#.#.#####
                              |#.#...#.#.#.....#.#.....#
                              |#.#######.#.###.#.#####.#
                              |#...#...#.#...#.#.#...#.#
                              |#.#.#.###.###.#.#.###.#.#
                              |#.#....S#.....#S#...#..S#
                              |#########################""".stripMargin

  private val example = s"$firstRegion\n\n$secondRegion\n\n$thirdRegion"

  private def errorMessage[Answer](result: Either[AocError, Answer]): Option[String] = result match
    case Left(AocError.ParseError(_, message))   => Some(message)
    case Left(AocError.ValidationError(message)) => Some(message)
    case Left(AocError.FileReadError(_, _))      => None
    case Right(_)                                => None

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse - official example"):
      assertTrue(parse("sample", example).exists(regions =>
        regions.length == 3 && regions.map(region => region.robots.length) == Vector(3, 4, 3) &&
          regions.map(region => region.shelters.length) == Vector(3, 4, 3) &&
          regions.headOption.exists(region =>
            region.tiles.length == 7 && region.tiles.headOption.exists(_.length == 19)
          )
      ))
    ,
    test("parse - first region positions"):
      assertTrue(parse("sample", firstRegion).exists(regions =>
        regions.headOption.exists(region =>
          region.robots == Vector(Position(1, 1), Position(1, 7), Position(1, 13)) &&
            region.shelters == Vector(Position(5, 5), Position(5, 11), Position(5, 17))
        )
      ))
    ,
    test("parse - ragged rows are rejected"):
      assertTrue(
        errorMessage(parse("sample", "#@.S#\n#S#"))
          .contains("region 1 line 2: row width 3, expected 5")
      )
    ,
    test("parse - unknown tile is rejected"):
      assertTrue(
        errorMessage(parse("sample", "#@?S#")).contains("line 1 column 3: unknown tile '?'")
      )
    ,
    test("parse - mismatched robot and shelter counts are rejected"):
      assertTrue(
        errorMessage(parse("sample", "#@@#")).contains("region 1 has 2 robots and 0 shelters")
      )
    ,
    test("parse - empty input is rejected"):
      assertTrue(errorMessage(parse("sample", "\n")).contains("expected at least one robot region"))
    ,
    test("part1 - first official region is 28"):
      assertTrue(parse("sample", firstRegion).flatMap(part1) == Right(28L))
    ,
    test("part1 - second official region is 36"):
      assertTrue(parse("sample", secondRegion).flatMap(part1) == Right(36L))
    ,
    test("part1 - third official region is 48"):
      assertTrue(parse("sample", thirdRegion).flatMap(part1) == Right(48L))
    ,
    test("part1 - official example product is 48384"):
      assertTrue(parse("sample", example).flatMap(part1) == Right(48384L))
    ,
    test("part1 - single robot walks two steps to the shelter"):
      assertTrue(parse("sample", "#@.S#").flatMap(part1) == Right(2L))
    ,
    test("part1 - unreachable shelter reports a validation error"):
      val result = parse("sample", "#@#S#").flatMap(part1) match
        case Left(AocError.ValidationError(message)) => message ==
            "region 1 has no complete robot-to-shelter assignment"
        case _ => false
      assertTrue(result)
    ,
    test("part2 - first official region is 21"):
      assertTrue(parse("sample", firstRegion).flatMap(part2) == Right(21L))
    ,
    test("part2 - second official region is 16"):
      assertTrue(parse("sample", secondRegion).flatMap(part2) == Right(16L))
    ,
    test("part2 - third official region is 34"):
      assertTrue(parse("sample", thirdRegion).flatMap(part2) == Right(34L))
    ,
    test("part2 - official example product is 11424"):
      assertTrue(parse("sample", example).flatMap(part2) == Right(11424L))
    ,
    test("part2 - single robot walks two steps to the shelter"):
      assertTrue(parse("sample", "#@.S#").flatMap(part2) == Right(2L))
    ,
    test("part2 - robots sharing a cell are rejected"):
      assertTrue(
        errorMessage(parse("sample", "#@S@S#").flatMap(part2))
          .contains("region 1: robots 1 and 2 share walkable cell (0, 1)")
      )
    ,
    test("part2 - unreachable shelter reports a validation error"):
      val result = parse("sample", "#@#S#").flatMap(part2) match
        case Left(AocError.ValidationError(message)) => message ==
            "region 1 cannot settle its robots in broadcast mode"
        case _ => false
      assertTrue(result)
    ,
    test("readFile - real input"):
      readFile("inputs/Day10.txt").map(regions =>
        assertTrue(
          regions.length == 5,
          regions.map(_.robots.length) == Vector(4, 12, 5, 3, 2),
          regions.map(_.shelters.length) == Vector(4, 12, 5, 3, 2),
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day10-missing.txt").either.map { result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day10-missing.txt", _) => true
          case _                                                     => false
        })
      }
    ,
    test("part1 - real input"):
      readFile("inputs/Day10.txt").map(regions => assertTrue(part1(regions) == Right(53973319680L)))
    ,
    test("part2 - real input"):
      readFile("inputs/Day10.txt").map(regions => assertTrue(part2(regions) == Right(1120801500L))),
  )
  end spec

end Day10Test

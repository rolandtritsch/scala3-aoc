package aoc2024.day14

import aoc2024.util.AocError
import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val example = """p=0,4 v=3,-3
                          |p=6,3 v=-1,-3
                          |p=10,3 v=-1,2
                          |p=2,0 v=2,-1
                          |p=0,0 v=1,3
                          |p=3,0 v=-2,-2
                          |p=7,6 v=-1,-3
                          |p=3,0 v=-1,-2
                          |p=9,3 v=2,3
                          |p=7,3 v=-1,2
                          |p=2,4 v=2,-3
                          |p=9,5 v=-3,-3""".stripMargin

  private val exampleSpace = Space(11, 7)

  def spec: Spec[Any, Any] = suite("Day14")(
    test("parse - example robots"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.values.length) == Right(12),
        parsed.map(_.values.headOption) == Right(Some(Robot(Position(0, 4), Velocity(3, -3)))),
        parsed.map(_.values.lastOption) == Right(Some(Robot(Position(9, 5), Velocity(-3, -3)))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n") == parse("sample", example))
    ,
    test("parse - surrounding whitespace ignored"):
      assertTrue(
        parse("sample", example.linesIterator.map(line => s"  $line  ").mkString("\n")) ==
          parse("sample", example)
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected at least one robot"))
      )
    ,
    test("parse - blank line"):
      assertTrue(
        parse("sample", "p=0,4 v=3,-3\n\np=1,1 v=0,0") ==
          Left(AocError.ParseError("sample", "line 2: empty line"))
      )
    ,
    test("parse - malformed line"):
      assertTrue(
        parse("sample", "p=0,4") == Left(
          AocError.ParseError("sample", "line 1: expected 'p=<x>,<y> v=<dx>,<dy>', found 'p=0,4'")
        )
      )
    ,
    test("parse - coordinate out of range"):
      assertTrue(
        parse("sample", "p=99999999999999999999,4 v=3,-3") == Left(
          AocError.ParseError("sample", "line 1: X coordinate out of range: 99999999999999999999")
        )
      )
    ,
    test("parse - position outside the official space"):
      assertTrue(
        parse("sample", "p=101,4 v=3,-3") ==
          Left(AocError.ParseError("sample", "line 1: position (101, 4) outside the 101x103 space"))
      )
    ,
    test("parse - negative position"):
      assertTrue(
        parse("sample", "p=-1,4 v=3,-3") ==
          Left(AocError.ParseError("sample", "line 1: position (-1, 4) outside the 101x103 space"))
      )
    ,
    test("positionAfter - wraps around both edges"):
      val robot = Robot(Position(2, 4), Velocity(2, -3))
      assertTrue(
        positionAfter(robot, exampleSpace, 0) == Position(2, 4),
        positionAfter(robot, exampleSpace, 1) == Position(4, 1),
        positionAfter(robot, exampleSpace, 2) == Position(6, 5),
        positionAfter(robot, exampleSpace, 3) == Position(8, 2),
        positionAfter(robot, exampleSpace, 4) == Position(10, 6),
        positionAfter(robot, exampleSpace, 5) == Position(1, 3),
      )
    ,
    test("safetyFactor - official example"):
      assertTrue(
        parse("sample", example).map(robots => safetyFactor(robots, exampleSpace, 100)) == Right(12)
      )
    ,
    test("safetyFactor - robots on a midline are excluded"):
      val robots = Robots(Seq(
        Robot(Position(0, 0), Velocity(0, 0)),
        Robot(Position(5, 1), Velocity(0, 0)),
        Robot(Position(1, 3), Velocity(0, 0)),
      ))
      assertTrue(safetyFactor(robots, exampleSpace, 0) == 0)
    ,
    test("readFile - real input"):
      readFile("inputs/Day14.txt").map(robots => assertTrue(robots.values.length == 500))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day14-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day14-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("adjacentPairs - counts robots sharing a tile once"):
      val robots = Robots(Seq(
        Robot(Position(0, 0), Velocity(0, 0)),
        Robot(Position(0, 0), Velocity(0, 0)),
        Robot(Position(1, 0), Velocity(0, 0)),
      ))
      assertTrue(adjacentPairs(robots, exampleSpace, 0) == 1)
    ,
    test("adjacentPairs - edges do not wrap into neighbours"):
      val robots = Robots(Seq(
        Robot(Position(0, 0), Velocity(0, 0)),
        Robot(Position(10, 0), Velocity(0, 0)),
        Robot(Position(0, 6), Velocity(0, 0)),
      ))
      assertTrue(adjacentPairs(robots, exampleSpace, 0) == 0)
    ,
    test("adjacentPairs - counts both axes of one cluster"):
      val robots = Robots(Seq(
        Robot(Position(2, 2), Velocity(0, 0)),
        Robot(Position(3, 2), Velocity(0, 0)),
        Robot(Position(2, 3), Velocity(0, 0)),
      ))
      assertTrue(adjacentPairs(robots, exampleSpace, 0) == 2)
    ,
    test("pictureSecond - finds the first touching second"):
      val smallSpace = Space(5, 5)
      val robots =
        Robots(Seq(Robot(Position(0, 0), Velocity(0, 0)), Robot(Position(4, 0), Velocity(1, 0))))
      assertTrue(pictureSecond(robots, smallSpace) == 2L)
    ,
    test("periodOf - least common multiple of both wrap sizes"):
      assertTrue(periodOf(exampleSpace) == 77L, periodOf(Space(101, 103)) == 10403L)
    ,
    test("part1 - real input"):
      readFile("inputs/Day14.txt").map(robots => assertTrue(part1(robots) == 228457125L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day14.txt").map(robots => assertTrue(part2(robots) == 6493L)),
  )
  end spec

end Day14Test

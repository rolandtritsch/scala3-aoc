package aoc2025.day01

import aoc2025.util.AocError
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example = """L68
                          |L30
                          |R48
                          |L5
                          |R60
                          |L55
                          |L1
                          |L99
                          |R14
                          |L82""".stripMargin

  private val exampleRotations = Seq(
    Rotation(Direction.Left, 68),
    Rotation(Direction.Left, 30),
    Rotation(Direction.Right, 48),
    Rotation(Direction.Left, 5),
    Rotation(Direction.Right, 60),
    Rotation(Direction.Left, 55),
    Rotation(Direction.Left, 1),
    Rotation(Direction.Left, 99),
    Rotation(Direction.Right, 14),
    Rotation(Direction.Left, 82),
  )

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleRotations))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one rotation"))
      )
    ,
    test("parse - invalid direction"):
      assertTrue(
        parse("sample", "X12") ==
          Left(AocError.ParseError("sample", "line 1: expected direction L or R in 'X12'"))
      )
    ,
    test("parse - invalid distance"):
      assertTrue(
        parse("sample", "R-5") ==
          Left(AocError.ParseError("sample", "line 1: invalid distance '-5'"))
      )
    ,
    test("parse - trailing text"):
      assertTrue(
        parse("sample", "L12x") ==
          Left(AocError.ParseError("sample", "line 1: invalid distance '12x'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day01.txt").map(rotations => assertTrue(rotations.length == 4498))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day01-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day01-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(3L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day01.txt").map(rotations => assertTrue(part1(rotations) == 1129L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(6L))
    ,
    test("part2 - multiple wraps"):
      assertTrue(part2(Seq(Rotation(Direction.Right, 1000))) == 10L)
    ,
    test("part2 - real input"):
      readFile("inputs/Day01.txt").map(rotations => assertTrue(part2(rotations) == 6638L)),
  )
  end spec

end Day01Test

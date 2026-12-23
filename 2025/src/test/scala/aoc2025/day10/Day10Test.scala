package aoc2025.day10

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val example =
    """[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
      |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
      |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}""".stripMargin

  private val tiny = "[.#] (0) (1) {3,4}"

  private val tinyFactory = Factory(machines =
    Seq(Machine(
      diagram = LightDiagram(Seq(false, true)),
      buttons = Seq(Button(Seq(0)), Button(Seq(1))),
      joltages = Seq(3, 4),
    ))
  )

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse - tiny machine"):
      assertTrue(parse("sample", tiny) == Right(tinyFactory))
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.machines.length) == Right(3))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one machine"))
      )
    ,
    test("parse - missing diagram brackets"):
      assertTrue(
        parse("sample", ".## (0) {1}") == Left(
          AocError
            .ParseError("sample", "line 1: expected indicator diagram in [...], got '.## (0) {1}'")
        )
      )
    ,
    test("parse - invalid diagram character"):
      assertTrue(
        parse("sample", "[.#x] (0) {1}") == Left(
          AocError.ParseError("sample", "line 1, diagram column 3: invalid light character 'x'")
        )
      )
    ,
    test("parse - missing joltage braces"):
      assertTrue(
        parse("sample", "[.#] (0) 1,2") ==
          Left(AocError.ParseError("sample", "line 1: expected joltage requirements in {...}"))
      )
    ,
    test("parse - no buttons"):
      assertTrue(
        parse("sample", "[.#] {1}") ==
          Left(AocError.ParseError("sample", "line 1: expected at least one button"))
      )
    ,
    test("parse - invalid button format"):
      assertTrue(
        parse("sample", "[.#] 0 {1}") ==
          Left(AocError.ParseError("sample", "line 1: invalid button '0'"))
      )
    ,
    test("parse - empty button wiring"):
      assertTrue(
        parse("sample", "[.#] () {1}") ==
          Left(AocError.ParseError("sample", "line 1: invalid button '()'"))
      )
    ,
    test("parse - button repeats a light"):
      assertTrue(
        parse("sample", "[.#] (0,0) {1}") ==
          Left(AocError.ParseError("sample", "line 1: button '(0,0)' repeats a light"))
      )
    ,
    test("parse - button references unknown light"):
      assertTrue(
        parse("sample", "[.#] (0,2) {1}") ==
          Left(AocError.ParseError("sample", "line 1: button '(0,2)' references unknown light 2"))
      )
    ,
    test("parse - invalid index token"):
      assertTrue(
        parse("sample", "[.#] (0,x) {1}") ==
          Left(AocError.ParseError("sample", "line 1: invalid number 'x'"))
      )
    ,
    test("parse - invalid joltage token"):
      assertTrue(
        parse("sample", "[.#] (0) {1,}") ==
          Left(AocError.ParseError("sample", "line 1: invalid number ''"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day10.txt").map(factory => assertTrue(factory.machines.length == 163))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day10-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day10-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - tiny machine"):
      assertTrue(parse("sample", tiny).flatMap(part1) == Right(1))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).flatMap(part1) == Right(7))
    ,
    test("part1 - real input"):
      readFile("inputs/Day10.txt").flatMap(factory => ZIO.fromEither(part1(factory)))
        .map(answer => assertTrue(answer == 417))
    ,
    test("part2 - tiny machine"):
      assertTrue(parse("sample", tiny).flatMap(part2) == Right(7))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).flatMap(part2) == Right(33))
    ,
    test("part2 - real input"):
      readFile("inputs/Day10.txt").flatMap(factory => ZIO.fromEither(part2(factory)))
        .map(answer => assertTrue(answer == 16765)),
  )
  end spec

end Day10Test

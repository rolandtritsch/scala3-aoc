package aoc2020.day12

import aoc2020.util.AocError
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example: String = Seq("F10", "N3", "F7", "R90", "F11").mkString("\n")

  private val exampleInput: Input = Input(Seq(
    Action.Forward(10),
    Action.North(3),
    Action.Forward(7),
    Action.TurnRight(90),
    Action.Forward(11),
  ))

  def spec: Spec[Any, AocError] = suite("Day12")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates surrounding whitespace") {
      assertTrue(
        parse("test", "  F10  \n N3 ") == Right(Input(Seq(Action.Forward(10), Action.North(3))))
      )
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "F10\n\nN3").isLeft)),
    test("parse rejects an unknown action")(assertTrue(parse("test", "X5").isLeft)),
    test("parse rejects a missing value")(assertTrue(parse("test", "F").isLeft)),
    test("parse rejects a non-digit value")(assertTrue(parse("test", "F1x").isLeft)),
    test("parse rejects a negative value")(assertTrue(parse("test", "F-3").isLeft)),
    test("parse rejects turn degrees not divisible by 90")(
      assertTrue(parse("test", "L45").isLeft, parse("test", "R100").isLeft)
    ),
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 25)),
    test("real input: part1") {
      for
        input <- readFile("inputs/Day12.txt")
        result = part1(input)
      yield assertTrue(result == 2297)
    },
    test("part2 matches the official example")(assertTrue(part2(exampleInput) == 286)),
    test("real input: part2") {
      for
        input <- readFile("inputs/Day12.txt")
        result = part2(input)
      yield assertTrue(result == 89984)
    },
  )
  end spec

end Day12Test

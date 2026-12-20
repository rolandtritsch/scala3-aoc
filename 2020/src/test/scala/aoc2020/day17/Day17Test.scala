package aoc2020.day17

import aoc2020.util.AocError
import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val example: String = ".#.\n..#\n###"

  private val exampleInput: Input =
    Input(Set(Cell(1, 0), Cell(2, 1), Cell(0, 2), Cell(1, 2), Cell(2, 2)))

  def spec: Spec[Any, AocError] = suite("Day17")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates surrounding whitespace") {
      assertTrue(parse("test", " .#. \n ..# \n ### \n") == Right(exampleInput))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty row")(assertTrue(parse("test", ".#.\n\n###").isLeft)),
    test("parse rejects rows of different widths")(assertTrue(parse("test", ".#.\n##").isLeft)),
    test("parse rejects an unknown cell symbol")(assertTrue(parse("test", ".#.\n..x\n###").isLeft)),
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 112)),
    test("part2 matches the official example")(assertTrue(part2(exampleInput) == 848)),
    test("real input: part1") {
      for
        input <- readFile("inputs/Day17.txt")
        result = part1(input)
      yield assertTrue(result == 333)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day17.txt")
        result = part2(input)
      yield assertTrue(result == 2676)
    },
  )
  end spec

end Day17Test

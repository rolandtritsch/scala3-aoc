package aoc2019.day19

import aoc2019.util.AocError
import zio.*
import zio.test.*

object Day19Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day19")(
    test("parse single value")(assertTrue(parse("test", "42") == Right(Input(Memory(42L))))),
    test("parse comma-separated values") {
      assertTrue(parse("test", "1,2,3") == Right(Input(Memory(1L, 2L, 3L))))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-numeric token")(assertTrue(parse("test", "1,abc,3").isLeft)),
    test("part1: count affected points in 50x50 area") {
      for
        input <- readFile("inputs/Day19.txt")
        result = part1(input)
      yield assertTrue(result > 0L)
    },
  )
  end spec

end Day19Test

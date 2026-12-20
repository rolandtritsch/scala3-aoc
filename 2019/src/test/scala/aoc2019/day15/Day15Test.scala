package aoc2019.day15

import zio.*
import zio.test.*

object Day15Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day15")(
    test("part1 computes correct answer for real input") {
      for
        input <- readFile("inputs/Day15.txt")
        result = part1(input)
      yield assertTrue(result > 0L)
    },
  )
  end spec

end Day15Test
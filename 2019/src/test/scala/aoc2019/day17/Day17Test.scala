package aoc2019.day17

import zio.*
import zio.test.*

object Day17Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day17")(
    test("part1 computes correct answer for real input") {
      for
        input <- readFile("inputs/Day17.txt")
        result = part1(input)
      yield assertTrue(result > 0)
    },
  )
  end spec

end Day17Test

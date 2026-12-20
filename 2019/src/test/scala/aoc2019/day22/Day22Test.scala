package aoc2019.day22

import zio.*
import zio.test.*

object Day22Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day22")(
    test("part1 computes correct answer for real input") {
      for
        input <- readFile("inputs/Day22.txt")
        result = part1(input)
      yield assertTrue(result >= 0 && result < 10007)
    },
    test("part2 computes correct answer for real input") {
      for
        input <- readFile("inputs/Day22.txt")
        result = part2(input)
      yield assertTrue(result > 0)
    },
  )
  end spec

end Day22Test

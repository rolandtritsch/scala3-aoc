package aoc2019.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day21")(
    test("part1 springscript ASCII encoding is correct") {
      val expected = Seq(78L, 79L, 84L, 32L, 65L, 32L, 74L, 10L)
      val actual = springscriptInput.take(8)
      assertTrue(actual == expected)
    },
    test("part1 program input ends with WALK followed by newline") {
      val lastBytes = springscriptInput.takeRight(5)
      assertTrue(lastBytes == Seq(87L, 65L, 76L, 75L, 10L))
    },
  )
  end spec

end Day21Test

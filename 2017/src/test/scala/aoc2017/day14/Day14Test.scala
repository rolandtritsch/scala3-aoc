package aoc2017.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day14")(
    test("part1 - example from problem (flqrgnkx)"):
      val key = Key("flqrgnkx")
      assertTrue(part1(key) == 8108)
  )

end Day14Test

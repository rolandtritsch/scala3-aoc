package aoc2017.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day14")(
    test("part1 - example from problem (flqrgnkx)"):
      val key = Key("flqrgnkx")
      assertTrue(part1(key) == 8108)
    ,
    test("part2 - example from problem (flqrgnkx)"):
      val key = Key("flqrgnkx")
      assertTrue(part2(key) == 1242)
    ,
    test("part2 real input"):
      for input <- readFile("inputs/Day14.txt") yield assertTrue(part2(input) == 1069),
  )
  end spec

end Day14Test

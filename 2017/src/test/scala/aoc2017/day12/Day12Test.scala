package aoc2017.day12

import zio.Scope
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  def spec: Spec[Environment & (TestEnvironment & Scope), Any] = suite("Day12")(
    test("part1 example") {
      val input = """0 <-> 2
1 <-> 1
2 <-> 0, 3, 4
3 <-> 2, 4
4 <-> 2, 3, 6
5 <-> 6
6 <-> 4, 5"""
      val parsed = parse("test", input)
      assertTrue(parsed.map(part1) == Right(6))
    },
    test("part2 example") {
      val input = """0 <-> 2
1 <-> 1
2 <-> 0, 3, 4
3 <-> 2, 4
4 <-> 2, 3, 6
5 <-> 6
6 <-> 4, 5"""
      val parsed = parse("test", input)
      assertTrue(parsed.map(part2) == Right(2))
    },
  )
  end spec

end Day12Test

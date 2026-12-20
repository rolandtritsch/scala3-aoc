package aoc2019.day12

import aoc2019.util.AocError
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day12")(
    test("parse a single moon line") {
      val result = parseMoon("<x=-7, y=-1, z=6>")
      assertTrue(result == Some(Moon(Vec3(-7, -1, 6), Vec3(0, 0, 0))))
    },
    test("parse all four lines") {
      val input = """<x=-1, y=0, z=2>
<x=2, y=-10, z=-7>
<x=4, y=-8, z=8>
<x=3, y=5, z=-1>"""
      val parsed = parse("test", input)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.moons.size == 4)
    },
    test("first example: total energy after 10 steps is 179") {
      val input = """<x=-1, y=0, z=2>
<x=2, y=-10, z=-7>
<x=4, y=-8, z=8>
<x=3, y=5, z=-1>"""
      val system = parse("test", input).toOption.get
      val result = (1 to 10).foldLeft(system)((sys, _) => step(sys))
      assertTrue(result.totalEnergy == 179)
    },
    test("second example: total energy after 100 steps is 1940") {
      val input = """<x=-8, y=-10, z=0>
<x=5, y=5, z=10>
<x=2, y=-7, z=3>
<x=9, y=-8, z=-3>"""
      val system = parse("test", input).toOption.get
      val result = (1 to 100).foldLeft(system)((sys, _) => step(sys))
      assertTrue(result.totalEnergy == 1940)
    },
    test("first example: period is 2772 steps") {
      val input = """<x=-1, y=0, z=2>
<x=2, y=-10, z=-7>
<x=4, y=-8, z=8>
<x=3, y=5, z=-1>"""
      val system = parse("test", input).toOption.get
      assertTrue(part2(system) == 2772L)
    },
    test("second example: period is 4686774924 steps") {
      val input = """<x=-8, y=-10, z=0>
<x=5, y=5, z=10>
<x=2, y=-7, z=3>
<x=9, y=-8, z=-3>"""
      val system = parse("test", input).toOption.get
      assertTrue(part2(system) == 4686774924L)
    },
  )
  end spec

end Day12Test

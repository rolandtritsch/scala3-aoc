package aoc2021.day17

import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val example = "target area: x=20..30, y=-10..-5"

  private def parsed(input: String): Option[TargetArea] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day17")(
    test("parse accepts the official example"):
      assertTrue(parsed(example).contains(TargetArea(20, 30, -10, -5)))
    ,
    test("parse accepts surrounding whitespace"):
      assertTrue(parsed(s"$example\n").contains(TargetArea(20, 30, -10, -5)))
    ,
    test("parse rejects malformed text")(assertTrue(parse("test", "target area: 20..30").isLeft)),
    test("parse rejects a descending x range"):
      assertTrue(parse("test", "target area: x=30..20, y=-10..-5").isLeft)
    ,
    test("parse rejects a descending y range"):
      assertTrue(parse("test", "target area: x=20..30, y=-5..-10").isLeft)
    ,
    test("parse rejects a target area behind the launch point"):
      assertTrue(parse("test", "target area: x=-30..-20, y=-10..-5").isLeft)
    ,
    test("parse rejects a target area above the launch point"):
      assertTrue(parse("test", "target area: x=20..30, y=5..10").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).exists(area => part1(area) == 45))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).exists(area => part2(area) == 112))
    ,
    test("real input: part1"):
      for
        area <- readFile("inputs/Day17.txt")
        result = part1(area)
      yield assertTrue(result == 4278)
    ,
    test("real input: part2"):
      for
        area <- readFile("inputs/Day17.txt")
        result = part2(area)
      yield assertTrue(result == 1994),
  )
  end spec

end Day17Test

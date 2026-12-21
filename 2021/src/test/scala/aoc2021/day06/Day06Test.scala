package aoc2021.day06

import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example = "3,4,3,1,2"

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse counts the official example timers"):
      val counts = parse("test", example).toOption.map(_.school.counts)
      assertTrue(counts == Some(Vector(0L, 1L, 1L, 2L, 1L, 0L, 0L, 0L, 0L)))
    ,
    test("parse accepts a trailing newline and spaces"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "   ").isLeft)),
    test("parse rejects a non-numeric timer")(assertTrue(parse("test", "3,x,1").isLeft)),
    test("parse rejects a timer above 8")(assertTrue(parse("test", "3,9").isLeft)),
    test("parse rejects a negative timer")(assertTrue(parse("test", "3,-1").isLeft)),
    test("parse rejects a blank token")(assertTrue(parse("test", "3,,1").isLeft)),
    test("simulate matches the official 18-day snapshot"):
      val size = parse("test", example).toOption
        .map(input => schoolSize(simulate(input.school, 18)))
      assertTrue(size == Some(26L))
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 5934L))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 26984457539L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day06.txt")
        result = part1(input)
      yield assertTrue(result == 389726L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day06.txt")
        result = part2(input)
      yield assertTrue(result == 1743335992042L),
  )
  end spec

end Day06Test

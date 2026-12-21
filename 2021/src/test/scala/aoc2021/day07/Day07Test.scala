package aoc2021.day07

import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example = "16,1,2,0,4,2,7,1,2,14"

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse keeps the crab positions in input order"):
      val positions = parse("test", example).toOption.map(_.swarm.positions.map(positionValue))
      assertTrue(positions == Some(Seq(16, 1, 2, 0, 4, 2, 7, 1, 2, 14)))
    ,
    test("parse accepts a trailing newline and spaces"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "   ").isLeft)),
    test("parse rejects a non-numeric position")(assertTrue(parse("test", "16,x,2").isLeft)),
    test("parse rejects a negative position")(assertTrue(parse("test", "16,-1").isLeft)),
    test("parse rejects a blank token")(assertTrue(parse("test", "16,,2").isLeft)),
    test("linear fuel matches the official alignment at 2"):
      val fuel = parse("test", example).toOption
        .map(input => linearFuelTo(input.swarm, position(2)))
      assertTrue(fuel == Some(37L))
    ,
    test("linear fuel matches the official alignment at 1"):
      val fuel = parse("test", example).toOption
        .map(input => linearFuelTo(input.swarm, position(1)))
      assertTrue(fuel == Some(41L))
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 37L))
    ,
    test("quadratic fuel matches the official alignment at 5"):
      val fuel = parse("test", example).toOption
        .map(input => quadraticFuelTo(input.swarm, position(5)))
      assertTrue(fuel == Some(168L))
    ,
    test("quadratic fuel matches the official alignment at 2"):
      val fuel = parse("test", example).toOption
        .map(input => quadraticFuelTo(input.swarm, position(2)))
      assertTrue(fuel == Some(206L))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 168L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day07.txt")
        result = part1(input)
      yield assertTrue(result == 356992L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day07.txt")
        result = part2(input)
      yield assertTrue(result == 101268110L),
  )
  end spec

end Day07Test

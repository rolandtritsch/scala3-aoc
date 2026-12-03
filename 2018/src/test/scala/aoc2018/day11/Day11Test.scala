package aoc2018.day11

import zio.test.*

object Day11Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse - rejects malformed serial numbers"):
      assertTrue(
        Seq("", "abc", "-5", "1\n2", "1.5", "12 3").forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - accepts a single serial number"):
      assertTrue(
        parse("sample", "18").map(serialValue) == Right(18),
        parse("sample", "18\n").map(serialValue) == Right(18),
      )
    ,
    test("powerLevel - official examples"):
      assertTrue(
        powerLevel(3, 5, 8) == 4,
        powerLevel(122, 79, 57) == -5,
        powerLevel(217, 196, 39) == 0,
        powerLevel(101, 153, 71) == 4,
      )
    ,
    test("part1 - example serial 18"):
      assertTrue(parse("sample", "18").map(part1).contains(Coordinate(33, 45)))
    ,
    test("part1 - example serial 42"):
      assertTrue(parse("sample", "42").map(part1).contains(Coordinate(21, 61)))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day11.txt").map(serial => assertTrue(part1(serial) == Coordinate(21, 77)))
    ,
    test("part2 - example serial 18"):
      assertTrue(parse("sample", "18").map(part2).contains(Square(90, 269, 16)))
    ,
    test("part2 - example serial 42"):
      assertTrue(parse("sample", "42").map(part2).contains(Square(232, 251, 12)))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day11.txt").map(serial => assertTrue(part2(serial) == Square(224, 222, 27))),
  )
  end spec

end Day11Test

package aoc2017.day06

import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val part1Answer = 14029
  private val part2Answer = 2765

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid banks"):
      assertTrue(parse("sample", "10\t3\t15\t10").map(_.banks) == Right(Vector(10, 3, 15, 10)))
    ,
    test("part1 - example from problem"):
      val input = Input(Vector(0, 2, 7, 0))
      assertTrue(part1(input) == 5)
    ,
    test("part1 - real input"):
      readFile("inputs/Day06.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example from problem"):
      val input = Input(Vector(0, 2, 7, 0))
      assertTrue(part2(input) == 4)
    ,
    test("part2 - real input"):
      readFile("inputs/Day06.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day06Test

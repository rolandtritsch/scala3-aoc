package aoc2018.day08

import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val part1Answer = 36566
  private val part2Answer = 30548

  private val example = "2 3 0 3 10 11 12 1 1 0 1 99 2 1 1 2"

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse - rejects malformed input"):
      assertTrue(
        Seq(
          "",
          "not a tree",
          "2 3 0 3 10 11 12 1 1 0 1 99 2 1 1",
          "a 3 0 3 10 11 12",
          "2 3",
          "-1 0",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right(138))
    ,
    test("part2 - example"):
      assertTrue(parse("sample", example).map(part2) == Right(66))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day08.txt").map(node => assertTrue(part1(node) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day08.txt").map(node => assertTrue(part2(node) == part2Answer)),
  )
  end spec

end Day08Test

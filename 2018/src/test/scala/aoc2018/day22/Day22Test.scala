package aoc2018.day22

import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val part1Answer = 11843
  private val part2Answer = 1078
  private val part2ExampleAnswer = 45

  private val example = "depth: 510\ntarget: 10,10"

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(Scan(510, Coord(10, 10))))
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        parse("sample", "").isLeft,
        parse("sample", "depth: 510").isLeft,
        parse("sample", "depth: 510\ntarget: 10").isLeft,
        parse("sample", "target: 10,10").isLeft,
        parse("sample", "depth: -5\ntarget: 10,10").isLeft,
        parse("sample", "depth: 510\ntarget: -1,10").isLeft,
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(114))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(part2ExampleAnswer))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day22.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day22.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day22Test

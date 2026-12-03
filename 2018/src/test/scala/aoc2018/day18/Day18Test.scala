package aoc2018.day18

import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val part1Answer = 466312

  private val part2Answer = 176782

  private val example = List(
    ".#.#...|#.",
    ".....#|##|",
    ".|..|...#.",
    "..|#.....#",
    "#.#|||#|#|",
    "...#.||...",
    ".|....|...",
    "||...#|.#|",
    "|.||||..|.",
    "...#.|..|.",
  ).mkString("\n")

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse - rejects malformed input"):
      assertTrue(
        parse("sample", "").isLeft,
        parse("sample", "abc").isLeft,
        parse("sample", "..#\n..").isLeft,
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(1147))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day18.txt").map(area => assertTrue(part1(area) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day18.txt").map(area => assertTrue(part2(area) == part2Answer)),
  )
  end spec

end Day18Test

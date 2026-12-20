package aoc2020.day03

import aoc2020.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "..##.......",
    "#...#...#..",
    ".#....#..#.",
    "..#.#...#.#",
    ".#...##..#.",
    "..#.##.....",
    ".#.#.#....#",
    ".#........#",
    "#.##...#...",
    "#...##....#",
    ".#..#...#.#",
  ).mkString("\n")

  private val exampleFirstRow: Seq[Terrain] = Seq(
    Terrain.Open,
    Terrain.Open,
    Terrain.Tree,
    Terrain.Tree,
    Terrain.Open,
    Terrain.Open,
    Terrain.Open,
    Terrain.Open,
    Terrain.Open,
    Terrain.Open,
    Terrain.Open,
  )

  def spec: Spec[Any, AocError] = suite("Day03")(
    test("parse reads the official example") {
      val parsed = parse("test", example)
      assertTrue(
        parsed.toOption.flatMap(_.rows.headOption) == Some(exampleFirstRow),
        parsed.toOption.exists(_.rows.length == 11),
      )
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank row")(assertTrue(parse("test", ".#\n\n#.").isLeft)),
    test("parse rejects ragged rows")(assertTrue(parse("test", ".#\n#..").isLeft)),
    test("parse rejects an unknown map character")(assertTrue(parse("test", ".x").isLeft)),
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 7))
    },
    test("part1 wraps around the map's right edge") {
      val parsed = parse("test", ".#\n.#")
      assertTrue(parsed.toOption.exists(input => part1(input) == 1))
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 336L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day03.txt")
        result = part1(input)
      yield assertTrue(result == 195)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day03.txt")
        result = part2(input)
      yield assertTrue(result == 3772314000L)
    },
  )
  end spec

end Day03Test

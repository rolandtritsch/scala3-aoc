package aoc2019.day10

import aoc2019.util.AocError
import zio.test.*

object Day10Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day10")(
    test("parse example 8x8 grid") {
      val input = """.#..#
.....
#####
....#
...##"""
      val parsed = parse("test", input)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.asteroids.size == 10)
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("small example: best location detects 8 asteroids") {
      val input = """.#..#
.....
#####
....#
...##"""
      val map = parse("test", input).toOption.get
      assertTrue(part1(map) == 8)
    },
    test("example 1: best is 5,8 with 33 asteroids") {
      val input = """......#.#.
#..#.#....
..#######.
.#.#.###..
.#..#.....
..#....#.#
#..#....#.
.##.#..###
##...#..#.
.#....####"""
      val map = parse("test", input).toOption.get
      assertTrue(part1(map) == 33)
    },
    test("example 2: best is 1,2 with 35 asteroids") {
      val input = """#.#...#.#.
.###....#.
.#....#...
##.#.#.#.#
....#.#.#.
.##..###.#
..#...##..
..##....##
......#...
.####.###."""
      val map = parse("test", input).toOption.get
      assertTrue(part1(map) == 35)
    },
    test("example 3: best is 6,3 with 41 asteroids") {
      val input = """.#..#..###
####.###.#
....###.#.
..###.##.#
##.##.#.#.
....###..#
..#.#..#.#
#..#.#.###
.##...##.#
.....#.#.."""
      val map = parse("test", input).toOption.get
      assertTrue(part1(map) == 41)
    },
    test("example 4: best is 11,13 with 210 asteroids") {
      val input = """.#..##.###...#######
##.############..##.
.#.######.########.#
.###.#######.####.#.
#####.##.#.##.###.##
..#####..#.#########
####################
#.####....###.#.#.##
##.#################
#####.##.###..####..
..######..##.#######
####.##.####...##..#
.#####..#.######.###
##...#.##########...
#.##########.#######
.####.#.###.###.#.##
....##.##.###..#####
.#.#.###########.###
#.#.#.#####.####.###
###.##.####.##.#..##"""
      val map = parse("test", input).toOption.get
      assertTrue(part1(map) == 210)
    },
  )
  end spec

end Day10Test

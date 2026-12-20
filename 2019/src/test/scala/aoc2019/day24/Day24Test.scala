package aoc2019.day24

import aoc2019.util.AocError
import zio.test.*

object Day24Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day24")(
    test("real input: biodiversity rating for first repeated layout") {
      for
        grid <- readFile("inputs/Day24.txt")
        result = part1(grid)
      yield assertTrue(result == 32526865L)
    },
    test("example: first repeated layout has biodiversity rating 2129920") {
      val input = """....#
#..#.
#..##
..#..
#...."""
      val grid = parse("test", input).toOption.get
      val result = part1(grid)
      assertTrue(result == 2129920L)
    },
    test("parse example input correctly") {
      val input = """....#
#..#.
#..##
..#..
#...."""
      val parsed = parse("test", input)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.cells.length == 25)
    },
    test("grid next generation matches example after 1 minute") {
      val input = """....#
#..#.
#..##
..#..
#...."""
      val grid = parse("test", input).toOption.get
      val after1 = """#..#.
####.
###.#
##.##
.##.."""
      val expected = parse("test", after1).toOption.get
      assertTrue(grid.next.cells == expected.cells)
    },
    test("grid next generation matches example after 4 minutes") {
      val input = """....#
#..#.
#..##
..#..
#...."""
      val grid = parse("test", input).toOption.get
      val after4 = """####.
....#
##..#
.....
##..."""
      val expected = parse("test", after4).toOption.get
      assertTrue(grid.next.next.next.next.cells == expected.cells)
    },
    test("biodiversity rating of example repeated layout") {
      val input = """.....
.....
.....
#....
.#..."""
      val grid = parse("test", input).toOption.get
      assertTrue(grid.biodiversityRating == 2129920L)
    },
  )
  end spec

end Day24Test

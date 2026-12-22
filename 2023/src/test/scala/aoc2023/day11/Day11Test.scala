package aoc2023.day11

import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example: String = """...#......
                                  |.......#..
                                  |#.........
                                  |..........
                                  |......#...
                                  |.#........
                                  |.........#
                                  |..........
                                  |.......#..
                                  |#...#.....""".stripMargin

  private def parsed(input: String): Option[Universe] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(universe =>
        universe.rowCount == 10 && universe.columnCount == 10 && universe.galaxies == Seq(
          Position(0, 3),
          Position(1, 7),
          Position(2, 0),
          Position(4, 6),
          Position(5, 1),
          Position(6, 9),
          Position(8, 7),
          Position(9, 0),
          Position(9, 4),
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts surrounding whitespace"):
      assertTrue(parsed(" # \n . \n") == Some(Universe(Seq(Position(0, 0)), 2, 1)))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an image without galaxies"):
      assertTrue(parse("test", "...\n...").isLeft)
    ,
    test("parse rejects ragged rows"):
      assertTrue(parse("test", ".#.\n.#").isLeft)
    ,
    test("parse rejects an invalid symbol"):
      assertTrue(parse("test", ".#.\n.x.").isLeft)
    ,
    test("expandedPositions stretches empty rows and columns"):
      assertTrue(
        parsed(example).map(expandedPositions(_, factor = 2L)) == Some(Seq(
          ExpandedPosition(0L, 4L),
          ExpandedPosition(1L, 9L),
          ExpandedPosition(2L, 0L),
          ExpandedPosition(5L, 8L),
          ExpandedPosition(6L, 1L),
          ExpandedPosition(7L, 12L),
          ExpandedPosition(10L, 9L),
          ExpandedPosition(11L, 0L),
          ExpandedPosition(11L, 5L),
        ))
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(374L))
    ,
    test("part1 of a single galaxy has no pairs"):
      assertTrue(parsed("#").map(part1) == Some(0L))
    ,
    test("part1 of two galaxies in one row counts the stretched gap"):
      assertTrue(parsed("#.#").map(part1) == Some(3L))
    ,
    test("shortestPathSum matches the official example expansion factors"):
      assertTrue(parsed(example).exists(universe =>
        shortestPathSum(universe, factor = 10L) == 1030L &&
          shortestPathSum(universe, factor = 100L) == 8410L
      ))
    ,
    test("real input: part1"):
      for
        universe <- readFile("inputs/Day11.txt")
        result = part1(universe)
      yield assertTrue(result == 9418609L)
    ,
    test("real input: part2"):
      for
        universe <- readFile("inputs/Day11.txt")
        result = part2(universe)
      yield assertTrue(result == 593821230983L),
  )
  end spec

end Day11Test

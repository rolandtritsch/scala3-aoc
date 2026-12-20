package aoc2019.day17

import zio.*
import zio.test.*

object Part1Spec extends ZIOSpecDefault:

  private val exampleOutput: Seq[Long] = """..#..........
                                           |..#..........
                                           |#######...###
                                           |#.#...#...#.#
                                           |#############
                                           |..#...#...#..
                                           |..#####...^..
                                           |""".stripMargin.map(_.toLong) :+ 10L

  override def spec: Spec[TestEnvironment, Any] = suite("Day17 Part1")(
    test("parse camera output into grid") {
      val grid = parseCameraOutput(exampleOutput)
      assertTrue(
        grid.length == 7,
        grid(0).mkString == "..#..........",
        grid(2).mkString == "#######...###",
      )
    },
    test("find intersections in example") {
      val grid = parseCameraOutput(exampleOutput)
      val intersections = findIntersections(grid)
      assertTrue(
        intersections.length == 4,
        intersections.contains((2, 2)), // (0-indexed) alignment = 2*2 = 4
        intersections.contains((4, 2)), // (0-indexed) alignment = 4*2 = 8
        intersections.contains((4, 6)), // (0-indexed) alignment = 4*6 = 24
        intersections.contains((4, 10)), // (0-indexed) alignment = 4*10 = 40
      )
    },
    test("alignment parameter sum for example") {
      val grid = parseCameraOutput(exampleOutput)
      val paramSum = findIntersections(grid).map: (r, c) =>
        r * c
      .sum
      assertTrue(paramSum == 76)
    },
  )

  end spec

end Part1Spec

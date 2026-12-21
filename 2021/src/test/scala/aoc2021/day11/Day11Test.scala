package aoc2021.day11

import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example = """5483143223
                          |2745854711
                          |5264556173
                          |6141336146
                          |6357385478
                          |4167524645
                          |2176841721
                          |6882881134
                          |4846848554
                          |5283751526""".stripMargin

  private val miniBefore = """11111
                             |19991
                             |19191
                             |19991
                             |11111""".stripMargin

  private val miniAfterOne = """34543
                               |40004
                               |50005
                               |40004
                               |34543""".stripMargin

  private val miniAfterTwo = """45654
                               |51115
                               |61116
                               |51115
                               |45654""".stripMargin

  private val afterStepOne = """6594254334
                               |3856965822
                               |6375667284
                               |7252447257
                               |7468496589
                               |5278635756
                               |3287952832
                               |7993992245
                               |5957959665
                               |6394862637""".stripMargin

  private def levelsOfText(text: String): Option[Vector[Int]] = parse("test", text).toOption
    .map(input => levelsOf(input.grid))

  private def runSteps(input: Input, steps: Int): (Vector[Int], Int) =
    val rows = input.grid.length
    val cols = input.grid.headOption.fold(0)(_.length)
    (1 to steps).foldLeft((levelsOf(input.grid), 0)) { case ((levels, total), _) =>
      val (nextLevels, flashes) = simulateStep(levels, rows, cols)
      (nextLevels, total + flashes)
    }
  end runSteps

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse reads the official example grid"):
      val parsed = parse("test", example).toOption.map(_.grid)
      assertTrue(
        parsed.map(grid => (grid.length, grid.headOption.map(_.length))) == Some((10, Some(10))),
        parsed.exists(grid => energyValue(grid.head.head) == 5),
        parsed.exists(grid => energyValue(grid.last.last) == 6),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty row"):
      assertTrue(parse("test", "11\n\n11").isLeft)
    ,
    test("parse rejects rows of different lengths"):
      assertTrue(parse("test", "111\n11").isLeft)
    ,
    test("parse rejects a non-digit energy character"):
      assertTrue(parse("test", "1x1").isLeft)
    ,
    test("simulateStep matches the mini example after one step"):
      val expected = levelsOfText(miniAfterOne)
      val actual = parse("test", miniBefore).toOption
        .map(input => simulateStep(levelsOf(input.grid), 5, 5)._1)
      assertTrue(actual == expected)
    ,
    test("simulateStep matches the mini example after two steps"):
      val expected = levelsOfText(miniAfterTwo)
      val actual = parse("test", miniBefore).toOption.map(input => runSteps(input, 2)._1)
      assertTrue(actual == expected)
    ,
    test("simulateStep matches the official example after one step"):
      val expected = levelsOfText(afterStepOne)
      val actual = parse("test", example).toOption.map(input => runSteps(input, 1)._1)
      assertTrue(actual == expected)
    ,
    test("runSteps matches 204 flashes after 10 official example steps"):
      val actual = parse("test", example).toOption.map(input => runSteps(input, 10)._2)
      assertTrue(actual == Some(204))
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 1656))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.flatMap(part2) == Some(195))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day11.txt")
        result = part1(input)
      yield assertTrue(result == 1700)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day11.txt")
        result = part2(input)
      yield assertTrue(result == Some(273)),
  )
  end spec

end Day11Test

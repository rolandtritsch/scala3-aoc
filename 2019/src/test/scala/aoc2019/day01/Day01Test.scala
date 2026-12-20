package aoc2019.day01

import aoc2019.util.AocError
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val examples: Seq[(String, Int)] =
    Seq("12" -> 2, "14" -> 2, "1969" -> 654, "100756" -> 33583)

  def spec: Spec[Any, AocError] = suite("Day01")(
    test("fuelRequired for examples") {
      assertTrue(
        fuelRequired(Mass(12)) == 2,
        fuelRequired(Mass(14)) == 2,
        fuelRequired(Mass(1969)) == 654,
        fuelRequired(Mass(100756)) == 33583,
      )
    },
    test("part1 sums fuel requirements") {
      val input = Input(examples.map((s, _) => Mass(s.toInt)))
      assertTrue(part1(input) == 2 + 2 + 654 + 33583)
    },
    test("parse single mass") {
      val input = "12"
      assertTrue(parse("test", input) == Right(Input(Seq(Mass(12)))))
    },
    test("parse multiple masses") {
      val input = "12\n14\n1969\n100756"
      val expected = Input(Seq(Mass(12), Mass(14), Mass(1969), Mass(100756)))
      assertTrue(parse("test", input) == Right(expected))
    },
    test("parse rejects empty line") {
      val input = "12\n\n14"
      assertTrue(parse("test", input).isLeft)
    },
    test("parse rejects non-numeric line") {
      val input = "abc"
      assertTrue(parse("test", input).isLeft)
    },
  )

  end spec

end Day01Test

package aoc2022.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example = """1000
                          |2000
                          |3000
                          |
                          |4000
                          |
                          |5000
                          |6000
                          |
                          |7000
                          |8000
                          |9000
                          |
                          |10000""".stripMargin

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse reads the official example Elves"):
      assertTrue(
        parse("test", example).toOption
          .exists(_.elves.map(totalCalories) == Seq(6000, 4000, 11000, 24000, 10000))
      )
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects consecutive blank lines")(assertTrue(
      parse("test", "1000\n\n\n2000").isLeft
    )),
    test("parse rejects a leading blank line")(assertTrue(parse("test", "\n1000").isLeft)),
    test("parse rejects a non-numeric line")(assertTrue(parse("test", "1000\nabc").isLeft)),
    test("parse rejects a negative calorie count")(assertTrue(parse("test", "-1").isLeft)),
    test("parse rejects a line with two tokens")(assertTrue(parse("test", "1000 2000").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 24000))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day01.txt")
        result = part1(input)
      yield assertTrue(result == 69795)
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 45000))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day01.txt")
        result = part2(input)
      yield assertTrue(result == 208437),
  )
  end spec

end Day01Test

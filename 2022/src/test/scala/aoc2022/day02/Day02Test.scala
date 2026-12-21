package aoc2022.day02

import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example = """A Y
                          |B X
                          |C Z""".stripMargin

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse reads the official example rounds"):
      assertTrue(parse("test", example).toOption.exists(_.rounds.size == 3))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a line with one symbol")(assertTrue(parse("test", "A").isLeft)),
    test("parse rejects a line with three symbols")(assertTrue(parse("test", "A Y Z").isLeft)),
    test("parse rejects an unknown opponent symbol")(assertTrue(parse("test", "D X").isLeft)),
    test("parse rejects an unknown response symbol")(assertTrue(parse("test", "A W").isLeft)),
    test("outcome covers win, draw, and loss"):
      assertTrue(
        outcome(Shape.Rock, Shape.Paper) == Outcome.Win,
        outcome(Shape.Rock, Shape.Rock) == Outcome.Draw,
        outcome(Shape.Rock, Shape.Scissors) == Outcome.Loss,
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 15))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 12))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day02.txt")
        result = part1(input)
      yield assertTrue(result == 10718)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day02.txt")
        result = part2(input)
      yield assertTrue(result == 14652),
  )
  end spec

end Day02Test

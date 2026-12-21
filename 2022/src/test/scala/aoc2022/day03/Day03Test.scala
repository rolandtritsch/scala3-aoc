package aoc2022.day03

import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example = """vJrwpWtwJgWrhcsFMMfFFhFp
                          |jqHRNqRjqzjGDLGLrsFMfFZSrLrFZsSL
                          |PmmdzqPrVvPwwTWBwg
                          |wMqvLMZHhHMvwLHjbvcjnnSBnvTQFn
                          |ttgJtRGJQctTZtZT
                          |CrZsJsPPZsGzwwsLwLmpwMDw""".stripMargin

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse reads the official example rucksacks"):
      assertTrue(parse("test", example).toOption.exists(_.rucksacks.size == 6))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an odd-length rucksack")(assertTrue(parse("test", "abc").isLeft)),
    test("parse rejects a non-letter item")(assertTrue(parse("test", "1a").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a rucksack with no shared item")(assertTrue(parse("test", "ab").isLeft)),
    test("parse rejects a rucksack with two shared items")(assertTrue(
      parse("test", "abba").isLeft
    )),
    test("priority follows lowercase 1-26 and uppercase 27-52"):
      assertTrue(
        parseItem("test", 1, 0, 'a').map(priority) == Right(1),
        parseItem("test", 1, 0, 'z').map(priority) == Right(26),
        parseItem("test", 1, 0, 'A').map(priority) == Right(27),
        parseItem("test", 1, 0, 'Z').map(priority) == Right(52),
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 157))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day03.txt")
        result = part1(input)
      yield assertTrue(result == 7997),
  )
  end spec

end Day03Test

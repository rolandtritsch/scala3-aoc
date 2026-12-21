package aoc2022.day04

import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example = """2-4,6-8
                          |2-3,4-5
                          |5-7,7-9
                          |2-8,3-7
                          |6-6,4-6
                          |2-6,4-8""".stripMargin

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse reads the official example pairs"):
      assertTrue(parse("test", example).toOption.exists(_.pairs.size == 6))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a single range")(assertTrue(parse("test", "1-2").isLeft)),
    test("parse rejects three ranges")(assertTrue(parse("test", "1-2,3-4,5-6").isLeft)),
    test("parse rejects a missing bound")(assertTrue(parse("test", "1-,3-4").isLeft)),
    test("parse rejects a non-numeric bound")(assertTrue(parse("test", "1-x,3-4").isLeft)),
    test("parse rejects an inverted range")(assertTrue(parse("test", "4-1,3-4").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 2))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day04.txt")
        result = part1(input)
      yield assertTrue(result == 599)
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 4))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day04.txt")
        result = part2(input)
      yield assertTrue(result == 928),
  )
  end spec

end Day04Test

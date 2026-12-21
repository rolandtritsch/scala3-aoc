package aoc2021.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val example = """NNCB
                          |
                          |CH -> B
                          |HH -> N
                          |CB -> H
                          |NH -> C
                          |HB -> C
                          |HC -> B
                          |HN -> C
                          |NN -> C
                          |BH -> H
                          |NC -> B
                          |NB -> B
                          |BN -> B
                          |BB -> N
                          |BC -> B
                          |CC -> N
                          |CN -> C""".stripMargin

  def spec: Spec[Any, Any] = suite("Day14")(
    test("parse reads the official example template and rules"):
      assertTrue(
        parse("test", example).toOption
          .exists(input => input.template.length == 4 && input.rules.size == 16)
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty template")(assertTrue(parse("test", "\nNN -> C").isLeft)),
    test("parse rejects a lowercase element"):
      assertTrue(parse("test", "NnCB\n\nNN -> C").isLeft)
    ,
    test("parse rejects a malformed rule")(assertTrue(parse("test", "NNCB\n\nNN->C").isLeft)),
    test("parse rejects a duplicate pair rule"):
      assertTrue(parse("test", "NNCB\n\nNN -> C\nNN -> C").isLeft)
    ,
    test("parse rejects input without rules")(assertTrue(parse("test", "NNCB\n\n").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).flatMap(part1) == Right(1588L))
    ,
    test("part1 reports a missing insertion rule"):
      assertTrue(parse("test", "AB\n\nAB -> C").flatMap(part1).isLeft)
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).flatMap(part2) == Right(2188189693529L))
    ,
    test("part2 reports a missing insertion rule"):
      assertTrue(parse("test", "AB\n\nAB -> C").flatMap(part2).isLeft)
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day14.txt")
        result = part1(input)
      yield assertTrue(result == Right(3284L))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day14.txt")
        result = part2(input)
      yield assertTrue(result == Right(4302675529689L)),
  )
  end spec

end Day14Test

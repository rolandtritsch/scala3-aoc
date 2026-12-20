package aoc2020.day19

import aoc2020.util.AocError
import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val example: String = """0: 4 1 5
                                  |1: 2 3 | 3 2
                                  |2: 4 4 | 5 5
                                  |3: 4 5 | 5 4
                                  |4: "a"
                                  |5: "b"
                                  |
                                  |ababbb
                                  |bababa
                                  |abbbab
                                  |aaabbb
                                  |aaaabbb""".stripMargin

  private val exampleInput: Input = Input(
    Map(
      0 -> Rule.Alternatives(Seq(Seq(4, 1, 5))),
      1 -> Rule.Alternatives(Seq(Seq(2, 3), Seq(3, 2))),
      2 -> Rule.Alternatives(Seq(Seq(4, 4), Seq(5, 5))),
      3 -> Rule.Alternatives(Seq(Seq(4, 5), Seq(5, 4))),
      4 -> Rule.Literal('a'),
      5 -> Rule.Literal('b'),
    ),
    Seq("ababbb", "bababa", "abbbab", "aaabbb", "aaaabbb"),
  )

  def spec: Spec[Any, AocError] = suite("Day19")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates CRLF line endings and surrounding whitespace") {
      val crlf = example.replace("\n", "\r\n")
      assertTrue(parse("test", crlf) == Right(exampleInput))
    },
    test("parse rejects a missing rule/message separator") {
      assertTrue(parse("test", "0: \"a\"\na").isLeft)
    },
    test("parse rejects empty messages")(assertTrue(parse("test", "0: \"a\"\n").isLeft)),
    test("parse rejects duplicate rule ids") {
      assertTrue(parse("test", "0: \"a\"\n0: \"b\"\n\nab").isLeft)
    },
    test("parse rejects unknown rule references") {
      assertTrue(parse("test", "0: 1\n1: 2\n\nab").isLeft)
    },
    test("parse rejects a missing rule 0")(assertTrue(parse("test", "1: \"a\"\n\na").isLeft)),
    test("parse rejects cyclic rules")(assertTrue(parse("test", "0: 1\n1: 0\n\nab").isLeft)),
    test("parse rejects a multi-character literal") {
      assertTrue(parse("test", "0: \"ab\"\n\nab").isLeft)
    },
    test("parse rejects a non-numeric rule reference") {
      assertTrue(parse("test", "0: a\n\na").isLeft)
    },
    test("parse rejects a message with a non-letter character") {
      assertTrue(parse("test", "0: \"a\"\n\nab1").isLeft)
    },
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 2)),
    test("real input: part1") {
      for
        input <- readFile("inputs/Day19.txt")
        result = part1(input)
      yield assertTrue(result == 124)
    },
  )
  end spec

end Day19Test

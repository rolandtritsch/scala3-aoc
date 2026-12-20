package aoc2020.day06

import aoc2020.util.AocError
import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example: String = """abc

                                  |a
                                  |b
                                  |c

                                  |ab
                                  |ac

                                  |a
                                  |a
                                  |a
                                  |a

                                  |b""".stripMargin

  def spec: Spec[Any, AocError] = suite("Day06")(
    test("parse splits blank-line-separated groups into people and questions") {
      val parsed = parse("test", example)
      val groupSizes = parsed.toOption.map(_.groups.map(_.people.length))
      val firstGroup = parsed.toOption.flatMap(_.groups.headOption)
        .map(group => group.people.flatMap(_.questions).map(questionValue).toSet)
      assertTrue(groupSizes == Some(Seq(1, 3, 2, 4, 1)), firstGroup == Some(Set('a', 'b', 'c')))
    },
    test("parse reads each person's answers separately") {
      val parsed = parse("test", "ab\nac")
      val answers = parsed.toOption
        .map(_.groups.flatMap(_.people).map(person => person.questions.map(questionValue).toSet))
      assertTrue(answers == Some(Seq(Set('a', 'b'), Set('a', 'c'))))
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", "  a  \n  \n  b  ")
      val groupSizes = parsed.toOption.map(_.groups.map(_.people.length))
      assertTrue(groupSizes == Some(Seq(1, 1)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a leading blank line")(assertTrue(parse("test", "\na").isLeft)),
    test("parse rejects consecutive blank lines")(assertTrue(parse("test", "a\n\n\nb").isLeft)),
    test("parse rejects an uppercase character")(assertTrue(parse("test", "aZ").isLeft)),
    test("parse rejects a non-letter character")(assertTrue(parse("test", "a1").isLeft)),
    test("parse rejects a duplicate question for one person") {
      assertTrue(parse("test", "aa").isLeft)
    },
    test("part1 matches the official example") {
      val result = parse("test", example).toOption.map(part1)
      assertTrue(result == Some(11))
    },
    test("part1 counts a repeated answer once per group") {
      val result = parse("test", "a\na\na").toOption.map(part1)
      assertTrue(result == Some(1))
    },
    test("part2 matches the official example") {
      val result = parse("test", example).toOption.map(part2)
      assertTrue(result == Some(6))
    },
    test("part2 counts only questions every person answered") {
      val result = parse("test", "ab\nac\nad").toOption.map(part2)
      assertTrue(result == Some(1))
    },
    test("part2 counts a group with no shared question as zero") {
      val result = parse("test", "a\nb").toOption.map(part2)
      assertTrue(result == Some(0))
    },
    test("part2 counts a single person's answers") {
      val result = parse("test", "abc").toOption.map(part2)
      assertTrue(result == Some(3))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day06.txt")
        result = part1(input)
      yield assertTrue(result == 6583)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day06.txt")
        result = part2(input)
      yield assertTrue(result == 3290)
    },
  )
  end spec

end Day06Test

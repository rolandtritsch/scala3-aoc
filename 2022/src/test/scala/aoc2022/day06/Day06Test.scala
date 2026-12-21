package aoc2022.day06

import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val examples = Seq(
    ("mjqjpqmgbljsphdztnvjfqwrcgsmlb", 7),
    ("bvwbjplbgvbhsrlpgdmjqwftvncz", 5),
    ("nppdvjthqldpwncqszvftbrmjlhg", 6),
    ("nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg", 10),
    ("zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw", 11),
  )

  private val messageExamples = Seq(
    ("mjqjpqmgbljsphdztnvjfqwrcgsmlb", 19),
    ("bvwbjplbgvbhsrlpgdmjqwftvncz", 23),
    ("nppdvjthqldpwncqszvftbrmjlhg", 23),
    ("nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg", 29),
    ("zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw", 26),
  )

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse accepts a datastream and surrounding whitespace"):
      assertTrue(parse("test", " mjqjpqm\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects internal whitespace")(assertTrue(parse("test", "ab cd").isLeft)),
    test("part1 matches every official example"):
      assertTrue(examples.forall { case (stream, expected) =>
        parse("test", stream).toOption.exists(input => part1(input).contains(expected))
      })
    ,
    test("part1 returns None when no marker fits"):
      assertTrue(parse("test", "abc").toOption.exists(input => part1(input).isEmpty))
    ,
    test("part2 matches every official example"):
      assertTrue(messageExamples.forall { case (stream, expected) =>
        parse("test", stream).toOption.exists(input => part2(input).contains(expected))
      })
    ,
    test("part2 returns None when no marker fits"):
      assertTrue(parse("test", "abcdefghijklm").toOption.exists(input => part2(input).isEmpty))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day06.txt")
        result = part1(input)
      yield assertTrue(result.contains(1100))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day06.txt")
        result = part2(input)
      yield assertTrue(result.contains(2421)),
  )
  end spec

end Day06Test

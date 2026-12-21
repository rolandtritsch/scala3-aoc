package aoc2022.day20

import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val example = """1
                          |2
                          |-3
                          |3
                          |-2
                          |0
                          |4""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  private def rotateToFirst(entries: Seq[Entry], value: Long): Seq[Long] =
    val values = entries.map(_.value)
    val index = values.indexOf(value)
    values.drop(index) ++ values.take(index)

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(_.values == Seq(1L, 2L, -3L, 3L, -2L, 0L, 4L)))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "1\n\n2\n0").isLeft)),
    test("parse rejects a non-numeric line")(assertTrue(parse("test", "1\nx\n0").isLeft)),
    test("parse rejects input with no zero")(assertTrue(parse("test", "1\n2\n3").isLeft)),
    test("parse rejects input with two zeros")(assertTrue(parse("test", "0\n1\n0").isLeft)),
    test("parse rejects a single number")(assertTrue(parse("test", "0").isLeft)),
    test("mix matches the official example circular order"):
      assertTrue(
        parsed(example).map(input => rotateToFirst(mix(input.values), 1L)) ==
          Some(Seq(1L, 2L, -3L, 4L, 0L, 3L, -2L))
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(3L))
    ,
    test("mixRounds matches the official example after one round"):
      assertTrue(
        parsed(example).map(input => rotateToFirst(mixRounds(input.values, 811589153L, 1), 0L)) ==
          Some(Seq(
            0L, -2434767459L, 3246356612L, -1623178306L, 2434767459L, 1623178306L, 811589153L,
          ))
      )
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(1623178306L))
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day20.txt") yield assertTrue(part1(input) == 9687L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day20.txt")
        result = part2(input)
      yield assertTrue(result == 1338310513297L),
  )
  end spec

end Day20Test

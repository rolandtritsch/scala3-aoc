package aoc2021.day03

import zio.*
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example = """00100
                          |11110
                          |10110
                          |10111
                          |10101
                          |01111
                          |00111
                          |11100
                          |10000
                          |11001
                          |00010
                          |01010""".stripMargin

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse reads the official example numbers"):
      val parsed = parse("test", example).toOption
      val firstBits = parsed.flatMap(_.numbers.headOption)
        .map(number => (0 until 5).flatMap(index => binaryNumberBit(number, index)))
      assertTrue(
        parsed.map(input => (input.numbers.length, input.width)) == Some((12, 5)),
        firstBits == Some(Seq(Bit.Zero, Bit.Zero, Bit.One, Bit.Zero, Bit.Zero)),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a non-binary character")(assertTrue(parse("test", "0100x").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "010\n\n101").isLeft)),
    test("parse rejects mixed widths")(assertTrue(parse("test", "010\n1011").isLeft)),
    test("part1 matches the official example"):
      assertTrue(
        parse("test", example).toOption.flatMap(input => part1(input).toOption) == Some(198)
      )
    ,
    test("part1 rejects a tied column"):
      val tied = parse("test", "0\n1").toOption
      assertTrue(tied.exists(input => part1(input).isLeft))
    ,
    test("part2 matches the official example"):
      assertTrue(
        parse("test", example).toOption.flatMap(input => part2(input).toOption) == Some(230)
      )
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day03.txt")
        result <- ZIO.fromEither(part1(input))
      yield assertTrue(result == 4191876)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day03.txt")
        result <- ZIO.fromEither(part2(input))
      yield assertTrue(result == 3414905),
  )
  end spec

end Day03Test

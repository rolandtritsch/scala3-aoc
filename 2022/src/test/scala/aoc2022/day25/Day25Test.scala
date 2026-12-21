package aoc2022.day25

import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example = """1=-0-2
                          |12111
                          |2=0=
                          |21
                          |2=01
                          |111
                          |20012
                          |112
                          |1=-1=
                          |1-12
                          |12
                          |1=
                          |122""".stripMargin

  /** The SNAFU brochure's pairs from the puzzle statement, small decimal values first. */
  private val brochure: Seq[(Long, String)] = Seq(
    1L -> "1",
    2L -> "2",
    3L -> "1=",
    4L -> "1-",
    5L -> "10",
    6L -> "11",
    7L -> "12",
    8L -> "2=",
    9L -> "2-",
    10L -> "20",
    15L -> "1=0",
    20L -> "1-0",
    2022L -> "1=11-2",
    12345L -> "1-0---0",
    314159265L -> "1121-1110-1=0",
  )

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  private def number(text: String): Option[SnafuNumber] =
    parsed(text).flatMap(_.numbers.headOption)

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse reads one SNAFU number per line, most significant digit first"):
      assertTrue(number("1=-0-2").contains(
        SnafuNumber(
          Seq(
            SnafuDigit.One,
            SnafuDigit.DoubleMinus,
            SnafuDigit.Minus,
            SnafuDigit.Zero,
            SnafuDigit.DoubleMinus,
            SnafuDigit.Two,
          )
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line"):
      assertTrue(parse("test", "1=0\n\n2=0=").isLeft)
    ,
    test("parse rejects an unknown digit"):
      assertTrue(parse("test", "1=0\n12x").isLeft)
    ,
    test("render writes the SNAFU symbols"):
      assertTrue(number("1=-0-2").map(render).contains("1=-0-2")),
    test("toDecimal matches the brochure decimal values"):
      for (decimal, snafu) <- brochure
      yield assertTrue(number(snafu).map(toDecimal).contains(BigInt(decimal)))
    ,
    test("toSnafu matches the brochure SNAFU values"):
      for (decimal, snafu) <- brochure
      yield assertTrue(render(toSnafu(BigInt(decimal))) == snafu)
    ,
    test("toSnafu writes zero as a single zero digit"):
      assertTrue(render(toSnafu(BigInt(0))) == "0")
    ,
    test("toSnafu writes negative values with a leading minus"):
      assertTrue(render(toSnafu(BigInt(-2))) == "=")
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(input => render(part1(input))) == Some("2=-1=0"))
    ,
  )
  end spec

end Day25Test

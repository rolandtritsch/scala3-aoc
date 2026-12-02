package aoc2018.day05

import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val part1Answer = 11546

  private val part2Answer = 5124

  private def polymer(value: String): Input =
    Input(value.zipWithIndex.flatMap((c, index) => parseUnit("sample", c, index + 1).toOption))

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects non-letter units"):
      assertTrue(Seq("ab1cd", "ab cd", "ab\ncd").forall(value => parse("sample", value).isLeft))
    ,
    test("parse - maps letters to kinds and polarities"):
      assertTrue(
        parse("sample", "aBc\n") == Right(Input(Seq(
          PolymerUnit('a', Polarity.Lower),
          PolymerUnit('b', Polarity.Upper),
          PolymerUnit('c', Polarity.Lower),
        )))
      )
    ,
    test("part1 - examples"):
      assertTrue(
        part1(polymer("aA")) == 0 && part1(polymer("abBA")) == 0 && part1(polymer("abAB")) == 4 &&
          part1(polymer("aabAAB")) == 6 && part1(polymer("dabAcCaCBAcCcaDA")) == 10
      )
    ,
    test("part2 - example"):
      assertTrue(part2(polymer("dabAcCaCBAcCcaDA")) == 4)
    ,
    test("readFile - real input"):
      readFile("inputs/Day05.txt")
        .map(input => assertTrue(part1(input) == part1Answer && part2(input) == part2Answer)),
  )
  end spec

end Day05Test

package aoc2018.day02

import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val part1Answer = 5976

  private val part2Answer = "xretqmmonskvzupalfiwhcfdb"

  private val exampleIds = Seq("abcdef", "bababc", "abbcde", "abcccd", "aabcdd", "abcdee", "ababab")

  private val exampleIdsPart2 = Seq("abcde", "fghij", "klmno", "pqrst", "fguij", "axcye", "wvxyz")

  private def boxIds(values: Seq[String]): Seq[BoxId] = values
    .flatMap(BoxId.parse("sample", _, 1).toOption)

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects blank or non-lowercase box IDs"):
      assertTrue(
        Seq("ABC", "abc def", "abc1", "abc\n\nabc").forall(value => parse("sample", value).isLeft)
      )
    ,
    test("parse - accepts lowercase box IDs split by newlines"):
      assertTrue(
        parse("sample", "abcdef\nbababc").map(_.ids.map(_.value)) == Right(Seq("abcdef", "bababc"))
      )
    ,
    test("part1 - example"):
      assertTrue(part1(Input(boxIds(exampleIds))) == 12)
    ,
    test("part1 - no letter repeats"):
      assertTrue(part1(Input(boxIds(Seq("abcdef")))) == 0)
    ,
    test("part2 - example"):
      assertTrue(part2(Input(boxIds(exampleIdsPart2))) == "fgij")
    ,
    test("part2 - no close pair"):
      assertTrue(part2(Input(boxIds(Seq("abc", "def")))) == "")
    ,
    test("readFile - real input"):
      readFile("inputs/Day02.txt")
        .map(input => assertTrue(part1(input) == part1Answer && part2(input) == part2Answer)),
  )
  end spec

end Day02Test

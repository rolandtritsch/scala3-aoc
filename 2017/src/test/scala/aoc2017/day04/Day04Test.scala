package aoc2017.day04

import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val part1Answer = 383

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid passphrase"):
      assertTrue(
        parse("sample", "aa bb cc dd ee").map(_.passphrases.head.words) ==
          Right(Seq("aa", "bb", "cc", "dd", "ee"))
      )
    ,
    test("part1 - example valid passphrase"):
      assertTrue(part1(Input(Seq(Passphrase(Seq("aa", "bb", "cc", "dd", "ee"))))) == 1)
    ,
    test("part1 - example invalid passphrase"):
      assertTrue(part1(Input(Seq(Passphrase(Seq("aa", "bb", "cc", "dd", "aa"))))) == 0)
    ,
    test("part1 - example valid different words"):
      assertTrue(part1(Input(Seq(Passphrase(Seq("aa", "bb", "cc", "dd", "aaa"))))) == 1)
    ,
    test("part1 - test input"):
      readFile("inputs/Day04Test.txt").map(input => assertTrue(part1(input) == 2))
    ,
    test("part1 - real input"):
      readFile("inputs/Day04.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day04Test

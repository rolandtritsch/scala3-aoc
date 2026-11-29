package aoc2017.day04

import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val part1Answer = 383
  private val part2Answer = 265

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
      readFile("inputs/Day04.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example valid no anagrams"):
      assertTrue(part2(Input(Seq(Passphrase(Seq("abcde", "fghij"))))) == 1)
    ,
    test("part2 - example invalid anagrams"):
      assertTrue(part2(Input(Seq(Passphrase(Seq("abcde", "xyz", "ecdab"))))) == 0)
    ,
    test("part2 - example valid distinct"):
      assertTrue(part2(Input(Seq(Passphrase(Seq("a", "ab", "abc", "abd", "abf", "abj"))))) == 1)
    ,
    test("part2 - example valid distinct ii"):
      assertTrue(part2(Input(Seq(Passphrase(Seq("iiii", "oiii", "ooii", "oooi", "oooo"))))) == 1)
    ,
    test("part2 - example invalid all anagrams"):
      assertTrue(part2(Input(Seq(Passphrase(Seq("oiii", "ioii", "iioi", "iiio"))))) == 0)
    ,
    test("part2 - test input"):
      readFile("inputs/Day04Test.txt").map(input => assertTrue(part2(input) == 2))
    ,
    test("part2 - real input"):
      readFile("inputs/Day04.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day04Test

package aoc2025.day03

import aoc2025.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example = """987654321111111
                          |811111111111119
                          |234234234234278
                          |818181911112111""".stripMargin

  private def bank(digits: String): BatteryBank =
    BatteryBank(digits.toSeq.flatMap(Joltage.fromDigit))

  private val exampleBanks = Seq(
    bank("987654321111111"),
    bank("811111111111119"),
    bank("234234234234278"),
    bank("818181911112111"),
  )

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleBanks))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one battery bank"))
      )
    ,
    test("parse - single battery"):
      assertTrue(
        parse("sample", "5") ==
          Left(AocError.ParseError("sample", "line 1: expected at least twelve batteries in '5'"))
      )
    ,
    test("parse - eleven batteries"):
      assertTrue(
        parse("sample", "12345678912") == Left(
          AocError
            .ParseError("sample", "line 1: expected at least twelve batteries in '12345678912'")
        )
      )
    ,
    test("parse - invalid joltage digit"):
      assertTrue(
        parse("sample", "1203") ==
          Left(AocError.ParseError("sample", "line 1: invalid joltage digit '0'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day03.txt").map(banks => assertTrue(banks.length == 200))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day03-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day03-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("maxJoltage - official example banks"):
      assertTrue(
        maxJoltage(bank("987654321111111")) == 98L,
        maxJoltage(bank("811111111111119")) == 89L,
        maxJoltage(bank("234234234234278")) == 78L,
        maxJoltage(bank("818181911112111")) == 92L,
      )
    ,
    test("maxJoltage - prefers earliest of equal leading digits"):
      assertTrue(maxJoltage(bank("199")) == 99L, maxJoltage(bank("919")) == 99L)
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(357L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day03.txt").map(banks => assertTrue(part1(banks) == 17207L))
    ,
    test("maxOrderedJoltage - official example banks"):
      assertTrue(
        maxOrderedJoltage(bank("987654321111111"), 12) == Some(987654321111L),
        maxOrderedJoltage(bank("811111111111119"), 12) == Some(811111111119L),
        maxOrderedJoltage(bank("234234234234278"), 12) == Some(434234234278L),
        maxOrderedJoltage(bank("818181911112111"), 12) == Some(888911112111L),
      )
    ,
    test("maxOrderedJoltage - too few batteries"):
      assertTrue(maxOrderedJoltage(bank("12345"), 12) == None)
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).flatMap(part2) == Right(3121910778619L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day03.txt").map(banks => assertTrue(part2(banks) == Right(170997883706617L))),
  )
  end spec

end Day03Test

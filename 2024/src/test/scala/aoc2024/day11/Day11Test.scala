package aoc2024.day11

import aoc2024.util.AocError
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example = "125 17"

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse - example stones"):
      assertTrue(parse("sample", example) == Right(Stones(Seq(BigInt(125), BigInt(17)))))
    ,
    test("parse - trims surrounding whitespace"):
      assertTrue(parse("sample", " 1  17 \n") == Right(Stones(Seq(BigInt(1), BigInt(17)))))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "  ") == Left(AocError.ParseError("sample", "expected at least one stone"))
      )
    ,
    test("parse - invalid stone"):
      assertTrue(
        parse("sample", "1 x") == Left(AocError.ParseError("sample", "stone 2: invalid number 'x'"))
      )
    ,
    test("blink - worked single blink"):
      assertTrue(
        blink(Stones(Seq(BigInt(0), BigInt(1), BigInt(10), BigInt(99), BigInt(999)))).values ==
          Seq(BigInt(1), BigInt(2024), BigInt(1), BigInt(0), BigInt(9), BigInt(9), BigInt(2021976))
      )
    ,
    test("blinkTimes - example after six blinks"):
      assertTrue(parse("sample", example).map(s => blinkTimes(s, 6).values.size) == Right(22))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(55312))
    ,
    test("readFile - real input"):
      readFile("inputs/Day11.txt").map(stones => assertTrue(stones.values.size == 8))
    ,
    test("part1 - real input"):
      readFile("inputs/Day11.txt").map(stones => assertTrue(part1(stones) == 193269))
    ,
    test("countAfterBlinks - example after twenty-five blinks"):
      assertTrue(parse("sample", example).map(s => countAfterBlinks(s, 25)) == Right(BigInt(55312)))
    ,
    test("part2 - real input"):
      readFile("inputs/Day11.txt")
        .map(stones => assertTrue(part2(stones) == BigInt("228449040027793"))),
  )
  end spec

end Day11Test

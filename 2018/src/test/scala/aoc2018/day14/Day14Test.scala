package aoc2018.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val part1Answer = "8610321414"

  private val part2Answer = 20258123

  def spec: Spec[Any, Any] = suite("Day14")(
    test("parse - accepts a non-negative integer"):
      assertTrue(parse("sample", "607331").map(_.recipeCount) == Right(607331))
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        parse("sample", "").isLeft,
        parse("sample", "abc").isLeft,
        parse("sample", "-5").isLeft,
        parse("sample", "12 34").isLeft,
      )
    ,
    test("part1 - official samples"):
      assertTrue(
        parse("sample", "9").map(part1) == Right("5158916779"),
        parse("sample", "5").map(part1) == Right("0124515891"),
        parse("sample", "18").map(part1) == Right("9251071085"),
        parse("sample", "2018").map(part1) == Right("5941429882"),
      )
    ,
    test("part2 - official samples"):
      assertTrue(
        parse("sample", "51589").map(part2) == Right(9),
        parse("sample", "01245").map(part2) == Right(5),
        parse("sample", "92510").map(part2) == Right(18),
        parse("sample", "59414").map(part2) == Right(2018),
      )
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day14.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day14.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day14Test

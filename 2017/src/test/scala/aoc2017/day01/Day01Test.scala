package aoc2017.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val part1Answer = 1223
  private val part2Answer = 1284

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects non-digit characters"):
      assertTrue(parse("sample", "12a34").isLeft)
    ,
    test("parse - accepts valid digit sequence"):
      assertTrue(parse("sample", "1122").map(_.digits.map(_.value)) == Right(Seq(1, 1, 2, 2)))
    ,
    test("part1 - example 1122"):
      assertTrue(part1(Input(Seq(1, 1, 2, 2).map(Digit(_).toOption.get))) == 3)
    ,
    test("part1 - example 1111"):
      assertTrue(part1(Input(Seq(1, 1, 1, 1).map(Digit(_).toOption.get))) == 4)
    ,
    test("part1 - example 1234"):
      assertTrue(part1(Input(Seq(1, 2, 3, 4).map(Digit(_).toOption.get))) == 0)
    ,
    test("part1 - example 91212129"):
      assertTrue(part1(Input(Seq(9, 1, 2, 1, 2, 1, 2, 9).map(Digit(_).toOption.get))) == 9)
    ,
    test("readFile - test"):
      readFile("inputs/Day01Test.txt")
        .map(obtained => assertTrue(parse("sample", "1122") == Right(obtained)))
    ,
    test("part1 - test input"):
      readFile("inputs/Day01Test.txt").map(input => assertTrue(part1(input) == 3))
    ,
    test("part1 - real input"):
      readFile("inputs/Day01.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example 1212"):
      assertTrue(part2(Input(Seq(1, 2, 1, 2).map(Digit(_).toOption.get))) == 6)
    ,
    test("part2 - example 1221"):
      assertTrue(part2(Input(Seq(1, 2, 2, 1).map(Digit(_).toOption.get))) == 0)
    ,
    test("part2 - example 123425"):
      assertTrue(part2(Input(Seq(1, 2, 3, 4, 2, 5).map(Digit(_).toOption.get))) == 4)
    ,
    test("part2 - example 123123"):
      assertTrue(part2(Input(Seq(1, 2, 3, 1, 2, 3).map(Digit(_).toOption.get))) == 12)
    ,
    test("part2 - example 12131415"):
      assertTrue(part2(Input(Seq(1, 2, 1, 3, 1, 4, 1, 5).map(Digit(_).toOption.get))) == 4)
    ,
    test("part2 - test input"):
      readFile("inputs/Day01Test.txt").map(input => assertTrue(part2(input) == 0))
    ,
    test("part2 - real input"):
      readFile("inputs/Day01.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day01Test

package aoc2017.day01

import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val part1Answer = 1223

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
      readFile("inputs/Day01.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day01Test

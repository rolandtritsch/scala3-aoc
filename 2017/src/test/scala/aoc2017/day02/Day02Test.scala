package aoc2017.day02

import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val part1Answer = 34925
  private val part2Answer = 221

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid row"):
      assertTrue(parse("sample", "5\t1\t9\t5").map(_.rows.head.values) == Right(Seq(5, 1, 9, 5)))
    ,
    test("parse - accepts multiple rows"):
      val input = "5\t1\t9\t5\n7\t5\t3\n2\t4\t6\t8"
      assertTrue(
        parse("sample", input).map(_.rows.map(_.values)) ==
          Right(Seq(Seq(5, 1, 9, 5), Seq(7, 5, 3), Seq(2, 4, 6, 8)))
      )
    ,
    test("part1 - example from problem"):
      val input = Input(Seq(Row(Seq(5, 1, 9, 5)), Row(Seq(7, 5, 3)), Row(Seq(2, 4, 6, 8))))
      assertTrue(part1(input) == 18)
    ,
    test("part1 - test input"):
      readFile("inputs/Day02Test.txt").map(input => assertTrue(part1(input) == 18))
    ,
    test("part1 - real input"):
      readFile("inputs/Day02.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - example from problem"):
      val input = Input(Seq(Row(Seq(5, 9, 2, 8)), Row(Seq(9, 4, 7, 3)), Row(Seq(3, 8, 6, 5))))
      assertTrue(part2(input) == 9)
    ,
    test("part2 - real input"):
      readFile("inputs/Day02.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day02Test

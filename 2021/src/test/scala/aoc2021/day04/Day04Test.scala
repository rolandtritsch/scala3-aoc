package aoc2021.day04

import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example = """7,4,9,5,11,17,23,2,0,14,21,24,10,16,13,6,15,25,12,22,18,20,8,19,3,26,1
                          |
                          |22 13 17 11  0
                          | 8  2 23  4 24
                          |21  9 14 16  7
                          | 6 10  3 18  5
                          | 1 12 20 15 19
                          |
                          | 3 15  0  2 22
                          | 9 18 13 17  5
                          |19  8  7 25 23
                          |20 11 10 24  4
                          |14 21 16 12  6
                          |
                          |14 21 17 24  4
                          |10 16 15  9 19
                          |18  8 23 26 20
                          |22 11 13  6  5
                          | 2  0 12  3  7""".stripMargin

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse reads the official example draws and boards"):
      val parsed = parse("test", example).toOption
      assertTrue(
        parsed.exists(
          _.draws == Seq(
            7, 4, 9, 5, 11, 17, 23, 2, 0, 14, 21, 24, 10, 16, 13, 6, 15, 25, 12, 22, 18, 20, 8, 19,
            3, 26, 1,
          )
        ) && parsed.exists(_.boards.length == 3) &&
          parsed.exists(_.boards.head.rows.head == Vector(22, 13, 17, 11, 0))
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an invalid draw number")(assertTrue(parse("test", "7,x").isLeft)),
    test("parse rejects input without boards")(assertTrue(parse("test", "7,4,9").isLeft)),
    test("parse rejects a board with too few rows"):
      assertTrue(parse("test", "7,4,9\n\n1 2 3 4 5\n6 7 8 9 10").isLeft)
    ,
    test("parse rejects a row with too few numbers"):
      assertTrue(
        parse("test", "7,4,9\n\n1 2 3 4\n6 7 8 9 10\n1 2 3 4 5\n1 2 3 4 5\n1 2 3 4 5").isLeft
      )
    ,
    test("parse rejects a negative board number"):
      assertTrue(
        parse("test", "7,4,9\n\n1 2 3 4 -5\n6 7 8 9 10\n1 2 3 4 5\n1 2 3 4 5\n1 2 3 4 5").isLeft
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).flatMap(part1) == Right(4512L))
    ,
    test("part1 reports an error when no board ever wins"):
      assertTrue(
        parse(
          "test",
          "1,2\n\n1 2 3 4 5\n6 7 8 9 10\n11 12 13 14 15\n16 17 18 19 20\n21 22 23 24 25",
        ).flatMap(part1).isLeft
      )
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).flatMap(part2) == Right(1924L))
    ,
    test("part2 reports an error when no board ever wins"):
      assertTrue(
        parse(
          "test",
          "1,2\n\n1 2 3 4 5\n6 7 8 9 10\n11 12 13 14 15\n16 17 18 19 20\n21 22 23 24 25",
        ).flatMap(part2).isLeft
      )
    ,
    test("real input: part1 and part2"):
      for
        input <- readFile("inputs/Day04.txt")
        result1 = part1(input)
        result2 = part2(input)
      yield assertTrue(result1 == Right(49686L), result2 == Right(26878L)),
  )
  end spec

end Day04Test

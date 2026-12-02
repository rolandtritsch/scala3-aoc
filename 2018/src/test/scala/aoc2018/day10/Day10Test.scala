package aoc2018.day10

import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val part1Answer = "GFNKCGGH"

  private val part2Answer = 10274

  private val example = """position=< 9,  1> velocity=< 0,  2>
                          |position=< 7,  0> velocity=<-1,  0>
                          |position=< 3, -2> velocity=<-1,  1>
                          |position=< 6, 10> velocity=<-2, -1>
                          |position=< 2, -4> velocity=< 2,  2>
                          |position=<-6, 10> velocity=< 2, -2>
                          |position=< 1,  8> velocity=< 1, -1>
                          |position=< 1,  7> velocity=< 1,  0>
                          |position=<-3, 11> velocity=< 1, -2>
                          |position=< 7,  6> velocity=<-1, -1>
                          |position=<-2,  3> velocity=< 1,  0>
                          |position=<-4,  3> velocity=< 2,  0>
                          |position=<10, -3> velocity=<-1,  1>
                          |position=< 5, 11> velocity=< 1, -2>
                          |position=< 4,  7> velocity=< 0, -1>
                          |position=< 8, -2> velocity=< 0,  1>
                          |position=<15,  0> velocity=<-2,  0>
                          |position=< 1,  6> velocity=< 1,  0>
                          |position=< 8,  9> velocity=< 0, -1>
                          |position=< 3,  3> velocity=<-1,  1>
                          |position=< 0,  5> velocity=< 0, -1>
                          |position=<-2,  2> velocity=< 2,  0>
                          |position=< 5, -2> velocity=< 1,  2>
                          |position=< 1,  4> velocity=< 2,  1>
                          |position=<-2,  7> velocity=< 2, -2>
                          |position=< 3,  6> velocity=<-1, -1>
                          |position=< 5,  0> velocity=< 1,  0>
                          |position=<-6,  0> velocity=< 2,  0>
                          |position=< 5,  9> velocity=< 1, -2>
                          |position=<14,  7> velocity=<-2,  0>
                          |position=<-3,  6> velocity=< 2, -1>
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse - rejects malformed stars"):
      assertTrue(
        Seq(
          "position=<9, 1>",
          "not a star",
          "position=<a, 1> velocity=<0, 2>",
          "position=<9, 1> velocity=<0, b>",
          "9, 1 velocity=<0, 2>",
          "position=<9, 1> velocity=<0, 2> extra",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts a signed star"):
      assertTrue(
        parse("sample", "position=<-6, 10> velocity=< 2, -2>") ==
          Right(Seq(Star(Coord(-6, 10), Coord(2, -2))))
      )
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right("HI"))
    ,
    test("part2 - example"):
      assertTrue(parse("sample", example).map(part2) == Right(3))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day10.txt").map(stars => assertTrue(part1(stars) == part1Answer))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day10.txt").map(stars => assertTrue(part2(stars) == part2Answer)),
  )
  end spec

end Day10Test

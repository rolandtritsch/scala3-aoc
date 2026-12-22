package aoc2023.day09

import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example: String = """0 3 6 9 12 15
                                  |1 3 6 10 15 21
                                  |10 13 16 21 30 45""".stripMargin

  private def parsed(input: String): Option[Seq[History]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(histories =>
        histories.map(_.values) == Seq(
          Seq(0L, 3L, 6L, 9L, 12L, 15L),
          Seq(1L, 3L, 6L, 10L, 15L, 21L),
          Seq(10L, 13L, 16L, 21L, 30L, 45L),
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts irregular spacing and negative values"):
      assertTrue(parsed("  4  -1\t2 ") == Some(Seq(History(Seq(4L, -1L, 2L)))))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "0 3 6\n\n1 3 6").isLeft)),
    test("parse rejects a non-numeric value"):
      assertTrue(parse("test", "0 3 x").isLeft)
    ,
    test("parse rejects an overflowing value"):
      assertTrue(parse("test", "0 99999999999999999999").isLeft)
    ,
    test("extrapolate matches the first official history"):
      assertTrue(extrapolate(History(Seq(0L, 3L, 6L, 9L, 12L, 15L))) == 18L)
    ,
    test("extrapolate matches the second official history"):
      assertTrue(extrapolate(History(Seq(1L, 3L, 6L, 10L, 15L, 21L))) == 28L)
    ,
    test("extrapolate matches the third official history"):
      assertTrue(extrapolate(History(Seq(10L, 13L, 16L, 21L, 30L, 45L))) == 68L)
    ,
    test("extrapolate repeats the only value of a single-value history"):
      assertTrue(extrapolate(History(Seq(7L))) == 7L)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(114L))
    ,
    test("extrapolateBackwards matches the first official history"):
      assertTrue(extrapolateBackwards(History(Seq(0L, 3L, 6L, 9L, 12L, 15L))) == -3L)
    ,
    test("extrapolateBackwards matches the second official history"):
      assertTrue(extrapolateBackwards(History(Seq(1L, 3L, 6L, 10L, 15L, 21L))) == 0L)
    ,
    test("extrapolateBackwards matches the third official history"):
      assertTrue(extrapolateBackwards(History(Seq(10L, 13L, 16L, 21L, 30L, 45L))) == 5L)
    ,
    test("extrapolateBackwards repeats the only value of a single-value history"):
      assertTrue(extrapolateBackwards(History(Seq(7L))) == 7L)
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(2L))
    ,
    test("real input: part1"):
      for
        histories <- readFile("inputs/Day09.txt")
        result = part1(histories)
      yield assertTrue(result == 1884768153L)
    ,
    test("real input: part2"):
      for
        histories <- readFile("inputs/Day09.txt")
        result = part2(histories)
      yield assertTrue(result == 1031L),
  )
  end spec

end Day09Test

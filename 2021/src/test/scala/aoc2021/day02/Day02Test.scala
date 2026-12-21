package aoc2021.day02

import zio.*
import zio.test.*

object Day02Test extends ZIOSpecDefault:

  private val example = """forward 5
                          |down 5
                          |forward 8
                          |up 3
                          |down 8
                          |forward 2""".stripMargin

  def spec: Spec[Any, Any] = suite("Day02")(
    test("parse reads the official example commands"):
      val parsed = parse("test", example).toOption.map(_.course)
      assertTrue(
        parsed == Some(Seq(
          Command.Forward(5),
          Command.Down(5),
          Command.Forward(8),
          Command.Up(3),
          Command.Down(8),
          Command.Forward(2),
        ))
      )
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", " forward 5 " + "\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an unknown direction")(assertTrue(parse("test", "sideways 3").isLeft)),
    test("parse rejects a non-numeric distance")(assertTrue(parse("test", "down x").isLeft)),
    test("parse rejects a negative distance")(assertTrue(parse("test", "up -2").isLeft)),
    test("parse rejects extra tokens")(assertTrue(parse("test", "forward 1 2").isLeft)),
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 150))
    ,
    test("part1 returns zero for an upward-only course"):
      assertTrue(parse("test", "up 3").toOption.exists(input => part1(input) == 0))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part2(input) == 900L))
    ,
    test("part2 scales forward depth by the current aim"):
      assertTrue(parse("test", "down 2\nforward 3").toOption.exists(input => part2(input) == 18L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day02.txt")
        result = part1(input)
      yield assertTrue(result == 1936494)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day02.txt")
        result = part2(input)
      yield assertTrue(result == 1997106066L),
  )
  end spec

end Day02Test

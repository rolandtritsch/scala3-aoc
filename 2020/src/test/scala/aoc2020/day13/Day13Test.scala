package aoc2020.day13

import aoc2020.util.AocError
import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example: String = "939\n7,13,x,x,59,x,31,19"

  private val exampleInput: Input =
    Input(939L, Seq(BusId(7), BusId(13), BusId(59), BusId(31), BusId(19)))

  def spec: Spec[Any, AocError] = suite("Day13")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates whitespace around entries") {
      assertTrue(
        parse("test", " 939 \n 7 , 13 , x ") == Right(Input(939L, Seq(BusId(7), BusId(13))))
      )
    },
    test("parse rejects the wrong number of lines") {
      assertTrue(
        parse("test", "").isLeft,
        parse("test", "939").isLeft,
        parse("test", "939\n7\n13").isLeft,
      )
    },
    test("parse rejects an invalid timestamp") {
      assertTrue(
        parse("test", "-1\n7").isLeft,
        parse("test", "abc\n7").isLeft,
        parse("test", "\n7").isLeft,
      )
    },
    test("parse rejects invalid bus entries") {
      assertTrue(
        parse("test", "939\n7,,13").isLeft,
        parse("test", "939\n7,0").isLeft,
        parse("test", "939\n7,-2").isLeft,
        parse("test", "939\n7,13a").isLeft,
        parse("test", "939\n7,13,").isLeft,
      )
    },
    test("parse rejects a bus list with no buses in service") {
      assertTrue(parse("test", "939\nx,x").isLeft)
    },
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 295L)),
    test("real input: part1") {
      for
        input <- readFile("inputs/Day13.txt")
        result = part1(input)
      yield assertTrue(result == 2305L)
    },
  )
  end spec

end Day13Test

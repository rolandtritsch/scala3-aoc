package aoc2020.day11

import aoc2020.util.AocError
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "L.LL.LL.LL",
    "LLLLLLL.LL",
    "L.L.L..L..",
    "LLLL.LL.LL",
    "L.LL.LL.LL",
    "L.LLLLL.LL",
    "..L.L.....",
    "LLLLLLLLLL",
    "L.LLLLLL.L",
    "L.LLLLL.LL",
  ).mkString("\n")

  private val exampleFirstRow: Seq[SeatState] = Seq(
    SeatState.Empty,
    SeatState.Floor,
    SeatState.Empty,
    SeatState.Empty,
    SeatState.Floor,
    SeatState.Empty,
    SeatState.Empty,
    SeatState.Floor,
    SeatState.Empty,
    SeatState.Empty,
  )

  def spec: Spec[Any, AocError] = suite("Day11")(
    test("parse reads the official example") {
      val parsed = parse("test", example)
      val firstRow = parsed.toOption.flatMap(_.rows.headOption)
      assertTrue(firstRow == Some(exampleFirstRow), parsed.toOption.exists(_.rows.length == 10))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank row")(assertTrue(parse("test", "L.\n\n.L").isLeft)),
    test("parse rejects ragged rows")(assertTrue(parse("test", "L.\n.LL").isLeft)),
    test("parse rejects an unknown seat character")(assertTrue(parse("test", "Lx").isLeft)),
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 37))
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 26))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day11.txt")
        result = part1(input)
      yield assertTrue(result == 2289)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day11.txt")
        result = part2(input)
      yield assertTrue(result == 2059)
    },
  )
  end spec

end Day11Test

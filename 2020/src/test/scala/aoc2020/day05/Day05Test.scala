package aoc2020.day05

import aoc2020.util.AocError
import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = "FBFBBFFRLR\nBFFFBBFRRR\nFFFBBBFRRR\nBBFFBBFRLL"

  def spec: Spec[Any, AocError] = suite("Day05")(
    test("parse official examples into rows, columns, and seat IDs") {
      val parsed = parse("test", example)
      val ids = parsed.toOption.map(_.passes.map(pass => seatIdValue(seatId(pass))))
      assertTrue(ids == Some(Seq(357, 567, 119, 820)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line of the wrong length")(assertTrue(parse("test", "FBFBBFFRL").isLeft)),
    test("parse rejects an unknown partition character")(assertTrue(
      parse("test", "FBFBBFFRLX").isLeft
    )),
    test("part1 returns the highest seat ID in the examples") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 820))
    },
    test("real input: highest seat ID") {
      for
        input <- readFile("inputs/Day05.txt")
        result = part1(input)
      yield assertTrue(result == 989)
    },
    test("real input: missing seat ID") {
      for
        input <- readFile("inputs/Day05.txt")
        result = part2(input)
      yield assertTrue(result == Some(548))
    },
  )
  end spec

end Day05Test

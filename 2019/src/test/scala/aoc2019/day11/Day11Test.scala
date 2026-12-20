package aoc2019.day11

import aoc2019.util.AocError
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day11")(
    test("parse sample Intcode") {
      val input = "104,1,104,0,3,0,104,1,104,0,3,0,104,1,104,0,3,0,104,1,104,0,3,0,104,1,104,0,99"
      val parsed = parse("test", input)
      assertTrue(parsed.isRight)
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse single value") {
      val parsed = parse("test", "99")
      assertTrue(parsed.isRight)
    },
    test("part2 produces expected registration identifier") {
      // Load the actual input and verify part2 returns the expected answer
      readFile("inputs/Day11.txt").map(part2).map: result =>
        assertTrue(result == "APUGURFH")
    },
  )
  end spec

end Day11Test

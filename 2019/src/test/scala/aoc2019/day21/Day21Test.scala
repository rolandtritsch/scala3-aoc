package aoc2019.day21

import zio.*
import zio.test.*

object Day21Test extends ZIOSpecDefault:

  def spec: Spec[TestEnvironment, Any] = suite("Day21")(
    test("part1 springscript ASCII encoding is correct") {
      val expected = Seq(78L, 79L, 84L, 32L, 65L, 32L, 74L, 10L)
      val actual = springscriptInput.take(8)
      assertTrue(actual == expected)
    },
    test("part1 program input ends with WALK followed by newline") {
      val lastBytes = springscriptInput.takeRight(5)
      assertTrue(lastBytes == Seq(87L, 65L, 76L, 75L, 10L))
    },
    test("part2 springscript first instruction is NOT A J") {
      val expected = Seq(78L, 79L, 84L, 32L, 65L, 32L, 74L, 10L)
      val actual = springscriptInputPart2.take(8)
      assertTrue(actual == expected)
    },
    test("part2 program input ends with RUN followed by newline") {
      val lastBytes = springscriptInputPart2.takeRight(4)
      assertTrue(lastBytes == Seq(82L, 85L, 78L, 10L))
    },
    test("part2 springscript has 11 instructions (10 springcode + RUN)") {
      val lines = springscriptInputPart2.foldLeft(Seq(Seq.empty[Long])) { (acc, byte) =>
        if byte == 10L then acc :+ Seq.empty[Long] else acc.init :+ (acc.last :+ byte)
      }.filter(_.nonEmpty)
      assertTrue(lines.length == 11)
    },
    test("part2 computes answer for real input") {
      for input <- readFile("inputs/Day21.txt") yield assertTrue(part2(input) == 1140450681L)
    },
  )
  end spec

end Day21Test

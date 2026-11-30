package aoc2017.day10

import zio.test.*

object Day10Test extends ZIOSpecDefault:

  private val part1Answer = 4114
  private val part2Answer = "2f8c3d2100fdd57cec130d928b0fd2dd"

  def spec: Spec[Any, Any] = suite("Day10")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects invalid integers"):
      assertTrue(parse("sample", "1,2,abc").isLeft)
    ,
    test("parse - rejects out of range lengths"):
      assertTrue(parse("sample", "300").isLeft)
    ,
    test("parse - accepts valid length sequence"):
      assertTrue(parse("sample", "3,4,1,5").map(_.lengths.map(_.value)) == Right(Seq(3, 4, 1, 5)))
    ,
    test("part1 - example from problem (size 5)"):
      // Example: list 0,1,2,3,4 with lengths 3,4,1,5 -> first two are 3,4 -> product 12
      val input = Input(Seq(3, 4, 1, 5).map(Length(_).toOption.get))
      val result = knotHashPart1(input, 5)
      assertTrue(result == 12)
    ,
    test("readFile - test"):
      readFile("inputs/Day10Test.txt")
        .map(obtained => assertTrue(parse("sample", "3,4,1,5") == Right(obtained)))
    ,
    test("part1 - real input"):
      readFile("inputs/Day10.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - empty string example"):
      assertTrue(part2("") == "a2582a3a0e66e6e86e3812dcb672a272")
    ,
    test("part2 - AoC 2017 example"):
      assertTrue(part2("AoC 2017") == "33efeb34ea91902bb2f59c9920caa6cd")
    ,
    test("part2 - 1,2,3 example"):
      assertTrue(part2("1,2,3") == "3efbe78a8d82f29979031a4aa0b16a9d")
    ,
    test("part2 - 1,2,4 example"):
      assertTrue(part2("1,2,4") == "63960835bcdc130f0b66d7ff4f6a5a8e")
    ,
    test("part2 - real input"):
      readFile("inputs/Day10.txt")
        .map(input => assertTrue(part2(input.lengths.map(_.value).mkString(",")) == part2Answer)),
  )
  end spec

  // Helper for testing with custom list size (for the example)
  private def knotHashPart1(input: Input, listSize: Int): Int =
    val lengths = input.lengths.map(_.value)
    val (finalList, _, _) = lengths.foldLeft((Array.tabulate(listSize)(identity), 0, 0)) {
      case ((list, currentPos, skipSize), length) =>
        for i <- 0 until length / 2 do
          val idx1 = (currentPos + i) % listSize
          val idx2 = (currentPos + length - 1 - i) % listSize
          val temp = list(idx1)
          list(idx1) = list(idx2)
          list(idx2) = temp
        val newPos = (currentPos + length + skipSize) % listSize
        val newSkip = skipSize + 1
        (list, newPos, newSkip)
    }
    finalList(0) * finalList(1)

  end knotHashPart1

end Day10Test

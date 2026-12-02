package aoc2018.day01

import aoc2018.util.AocError
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val part1Answer = 590
  private val part2Answer = 83445

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse - signed changes and whitespace"):
      assertTrue(
        parse("sample", " +1 \n-2\n+3").map(_.changes.map(changeValue)) == Right(Seq(1, -2, 3))
      )
    ,
    test("parse - rejects malformed and blank lines"):
      assertTrue(
        parse("sample", "+1\nabc\n+2").isLeft,
        parse("sample", "+1\n\n+2").isLeft,
        parse("sample", "+1\n  \n+2").isLeft,
      )
    ,
    test("parse - empty input is an empty change list"):
      assertTrue(parse("sample", "").map(_.changes.isEmpty) == Right(true))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day01-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day01-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official samples"):
      assertTrue(
        parse("sample", "+1\n+1\n+1").map(part1) == Right(3),
        parse("sample", "+1\n+1\n-2").map(part1) == Right(0),
        parse("sample", "-1\n-2\n-3").map(part1) == Right(-6),
        parse("sample", "+1\n-2\n+3\n+1").map(part1) == Right(3),
      )
    ,
    test("part1 - empty input"):
      assertTrue(parse("sample", "").map(part1) == Right(0))
    ,
    test("readFile - test"):
      readFile("inputs/Day01Test.txt")
        .map(obtained => assertTrue(parse("sample", "+1\n-2\n+3\n+1\n") == Right(obtained)))
    ,
    test("part1 - test input"):
      readFile("inputs/Day01Test.txt").map(input => assertTrue(part1(input) == 3))
    ,
    test("part1 - real input"):
      readFile("inputs/Day01.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - official samples"):
      assertTrue(
        parse("sample", "+1\n-1").map(part2) == Right(0),
        parse("sample", "+3\n+3\n+4\n-2\n-4").map(part2) == Right(10),
        parse("sample", "-6\n+3\n+8\n+5\n-6").map(part2) == Right(5),
        parse("sample", "+7\n+7\n-2\n-7\n-4").map(part2) == Right(14),
        parse("sample", "+1\n-2\n+3\n+1").map(part2) == Right(2),
      )
    ,
    test("part2 - test input"):
      readFile("inputs/Day01Test.txt").map(input => assertTrue(part2(input) == 2))
    ,
    test("part2 - real input"):
      readFile("inputs/Day01.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day01Test

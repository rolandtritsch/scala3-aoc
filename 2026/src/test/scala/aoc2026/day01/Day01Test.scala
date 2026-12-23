package aoc2026.day01

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day01Test extends ZIOSpecDefault:

  private val example = """57
                          |57
                          |55
                          |57
                          |76
                          |78
                          |57
                          |45
                          |43
                          |78
                          |43
                          |76
                          |43
                          |78
                          |57
                          |45
                          |57
                          |76
                          |43
                          |43
                          |76""".stripMargin

  private val exampleIds =
    Seq(57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76)

  def spec: Spec[Any, Any] = suite("Day01")(
    test("parse - official example"):
      assertTrue(
        parse("sample", example).map(_.map(containerIdValue)) == Right(exampleIds),
        parse("sample", example).map(_.length) == Right(21),
      )
    ,
    test("parse - surrounding whitespace is ignored"):
      assertTrue(
        parse("sample", "  57 \n\t43\n").map(_.map(containerIdValue)) == Right(Seq(57, 43))
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one container ID"))
      )
    ,
    test("parse - blank line"):
      assertTrue(
        parse("sample", "57\n\n43") == Left(AocError.ParseError("sample", "line 2: empty line"))
      )
    ,
    test("parse - non-numeric line"):
      assertTrue(
        parse("sample", "57\nx43") ==
          Left(AocError.ParseError("sample", "line 2: expected a non-negative integer: x43"))
      )
    ,
    test("parse - negative line"):
      assertTrue(
        parse("sample", "-57") ==
          Left(AocError.ParseError("sample", "line 1: expected a non-negative integer: -57"))
      )
    ,
    test("parse - out-of-range line"):
      assertTrue(
        parse("sample", "99999999999") == Left(
          AocError.ParseError("sample", "line 1: expected a non-negative integer: 99999999999")
        )
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(186276L))
    ,
    test("part1 - all distinct IDs pick the three smallest"):
      assertTrue(parse("sample", "1\n2\n3\n4\n5\n6").map(part1) == Right(6L))
    ,
    test("part1 - ties pick the smaller ID first"):
      assertTrue(parse("sample", "9\n9\n9\n7\n7\n7\n5\n5\n5\n5\n3").map(part1) == Right(315L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(193050L))
    ,
    test("part2 - ties pick the smaller ID first"):
      assertTrue(parse("sample", "9\n9\n9\n7\n7\n7\n5\n5\n5\n5\n3").map(part2) == Right(189L))
    ,
    test("part2 - all distinct IDs pick the three smallest"):
      assertTrue(parse("sample", "4\n3\n2\n1").map(part2) == Right(6L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day01.txt").map(list => assertTrue(list.length == 2033))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day01-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day01-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day01.txt").map(list => assertTrue(part1(list) == 122120325L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day01.txt").map(list => assertTrue(part2(list) == 134809948L)),
  )
  end spec

end Day01Test

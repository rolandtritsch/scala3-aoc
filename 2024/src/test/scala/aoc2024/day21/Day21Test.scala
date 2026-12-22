package aoc2024.day21

import aoc2024.util.AocError
import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example = """029A
                          |980A
                          |179A
                          |456A
                          |379A""".stripMargin

  def spec: Spec[Any, Any] = suite("Day21")(
    test("parse - example codes"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.codes.length) == Right(5),
        parsed.map(_.codes.head.buttons.length) == Right(4),
        parsed.map(_.codes.head.buttons.last) == Right(NumericButton.Activate),
        parsed.map(_.codes.last.buttons) == Right(Seq(
          NumericButton.Digit(NumericDigit.Three),
          NumericButton.Digit(NumericDigit.Seven),
          NumericButton.Digit(NumericDigit.Nine),
          NumericButton.Activate,
        )),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(126384L))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one door code"))
      )
    ,
    test("parse - empty line"):
      assertTrue(
        parse("sample", "029A\n\n179A") ==
          Left(AocError.ParseError("sample", "line 2: expected a door code"))
      )
    ,
    test("parse - missing trailing activate"):
      assertTrue(
        parse("sample", "029") ==
          Left(AocError.ParseError("sample", "line 1: expected a trailing 'A'"))
      )
    ,
    test("parse - missing digit before activate"):
      assertTrue(
        parse("sample", "A") ==
          Left(AocError.ParseError("sample", "line 1: expected a digit before 'A'"))
      )
    ,
    test("parse - invalid digit character"):
      assertTrue(
        parse("sample", "0x9A") ==
          Left(AocError.ParseError("sample", "line 1: invalid digit 'x' at column 2"))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(126384L))
    ,
    test("part1 - single code leading zero"):
      assertTrue(parse("sample", "029A").map(part1) == Right(68L * 29L))
    ,
    test("part1 - single code 980A"):
      assertTrue(parse("sample", "980A").map(part1) == Right(60L * 980L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(154115708116294L))
    ,
    test("part2 - single code leading zero"):
      assertTrue(parse("sample", "029A").map(part2) == Right(82050061710L * 29L))
    ,
    test("part2 - single code 980A"):
      assertTrue(parse("sample", "980A").map(part2) == Right(72242026390L * 980L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day21.txt").map(codes =>
        assertTrue(
          codes.codes.length == 5,
          part1(codes) == 215374L,
          part2(codes) == 260586897262600L,
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day21-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day21-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day21Test

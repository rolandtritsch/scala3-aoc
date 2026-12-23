package aoc2026.day05

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

  private val exampleButtons = Seq(
    Button.Append("9"),
    Button.Multiply(9L),
    Button.Divide(2L),
    Button.Replace("1", "9"),
    Button.Octal,
    Button.Backspace,
  )

  private def parseError(result: Either[AocError, Seq[Button]]): Option[String] = result match
    case Left(AocError.ParseError(_, message))   => Some(message)
    case Left(AocError.ValidationError(message)) => Some(message)
    case Left(AocError.FileReadError(_, _))      => None
    case Right(_)                                => None

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(exampleButtons))
    ,
    test("parse - whitespace across lines is ignored"):
      assertTrue(parse("sample", "  [3]\n\t[*9]  ").map(_.length) == Right(2))
    ,
    test("parse - empty input rejected"):
      assertTrue(parseError(parse("sample", "   ")).contains("expected at least one button"))
    ,
    test("parse - unbracketed token rejected"):
      assertTrue(parseError(parse("sample", "9")).exists(_.contains("expected a [button] token")))
    ,
    test("parse - unknown label rejected"):
      assertTrue(parseError(parse("sample", "[abc]")).exists(_.contains("unrecognized button")))
    ,
    test("parse - zero divisor rejected"):
      assertTrue(parseError(parse("sample", "[/0]")).exists(_.contains("divisor must be positive")))
    ,
    test("parse - malformed replacement rejected"):
      assertTrue(parseError(parse("sample", "[1->]")).exists(_.contains("expected [A->B]")))
    ,
    test("press - append replaces zero and appends otherwise"):
      assertTrue(press(Button.Append("3"), 0L) == 3L, press(Button.Append("3"), 3L) == 33L)
    ,
    test("press - multiply"):
      assertTrue(press(Button.Multiply(11L), 0L) == 0L, press(Button.Multiply(11L), 123L) == 1353L)
    ,
    test("press - divide rounds down"):
      assertTrue(press(Button.Divide(7L), 118L) == 16L, press(Button.Divide(7L), 16L) == 2L)
    ,
    test("press - replace"):
      assertTrue(
        press(Button.Replace("1", "8"), 101L) == 808L,
        press(Button.Replace("0", "8"), 0L) == 8L,
      )
    ,
    test("press - octal"):
      assertTrue(press(Button.Octal, 123L) == 173L, press(Button.Octal, 173L) == 255L)
    ,
    test("press - backspace"):
      assertTrue(
        press(Button.Backspace, 26L) == 2L,
        press(Button.Backspace, 2L) == 0L,
        press(Button.Backspace, 0L) == 0L,
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(4268L))
    ,
    test("part1 - single append button"):
      assertTrue(parse("sample", "[3]").map(part1) == Right(369L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day05.txt").map(buttons => assertTrue(buttons.length == 9))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day05-missing.txt").either.map { result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day05-missing.txt", _) => true
          case _                                                     => false
        })
      }
    ,
    test("part1 - real input"):
      readFile("inputs/Day05.txt").map(buttons => assertTrue(part1(buttons) == 23141L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(35332647L))
    ,
    test("part2 - press exceeding four digits does nothing"):
      assertTrue(parse("sample", "[9] [bksp]").map(part2) == Right(11106L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day05.txt").map(buttons => assertTrue(part2(buttons) == 40354128L)),
  )
  end spec

end Day05Test

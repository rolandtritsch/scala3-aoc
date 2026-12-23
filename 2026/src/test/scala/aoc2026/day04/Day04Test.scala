package aoc2026.day04

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val officialExample = """rgbrgbrgbr
                                  |?rv
                                  |o??v???y
                                  |??bg?v??
                                  |??b?????
                                  |???""".stripMargin

  private val officialPart2Document = """rro??
                                        |?g
                                        |?g???
                                        |??r?????
                                        |??g?
                                        |??
                                        |yy?v?o
                                        |???v
                                        |b?g??
                                        |?y??v?or
                                        |????r?o
                                        |??
                                        |?????
                                        |?r??v?r""".stripMargin

  private def exampleAnswer(barcode: String): Either[AocError, Long] = parse("sample", barcode)
    .map(part1)

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse - official example"):
      assertTrue(
        parse("sample", officialExample).map(_.head) == Right(Barcode(Seq(
          Some(Color.Red),
          Some(Color.Green),
          Some(Color.Blue),
          Some(Color.Red),
          Some(Color.Green),
          Some(Color.Blue),
          Some(Color.Red),
          Some(Color.Green),
          Some(Color.Blue),
          Some(Color.Red),
        )))
      )
    ,
    test("parse - illegible cells and blank lines"):
      assertTrue(
        parse("sample", "\n?rv\n\n") ==
          Right(Seq(Barcode(Seq(None, Some(Color.Red), Some(Color.Violet)))))
      )
    ,
    test("parse - unknown symbol is rejected"):
      assertTrue(
        parse("sample", "r?x") ==
          Left(AocError.ParseError("sample", "line 1 column 3: unknown symbol 'x'"))
      )
    ,
    test("parse - empty input is rejected"):
      assertTrue(
        parse("sample", "\n") ==
          Left(AocError.ParseError("sample", "expected at least one barcode"))
      )
    ,
    test("part1 - official example barcodes"):
      assertTrue(
        exampleAnswer("rgbrgbrgbr") == Right(3L),
        exampleAnswer("?rv") == Right(2L),
        exampleAnswer("o??v???y") == Right(5L),
        exampleAnswer("??bg?v??") == Right(4L),
        exampleAnswer("??b?????") == Right(1L),
        exampleAnswer("???") == Right(1L),
      )
    ,
    test("part1 - official example total"):
      assertTrue(parse("sample", officialExample).map(part1) == Right(16L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day04.txt")
        .map(barcodes => assertTrue(barcodes.length == 4025, barcodes.forall(_.cells.nonEmpty)))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day04-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day04-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day04.txt").map(barcodes => assertTrue(part1(barcodes) == 7993L))
    ,
    test("part2 - official example document"):
      assertTrue(parse("sample", officialPart2Document).map(part2) == Right(16L))
    ,
    test("part2 - newlines join lines into one barcode instead of summing them"):
      assertTrue(parse("sample", "rg\nrg").map(part2) == Right(2L))
    ,
    test("part2 - single illegible cell needs one instruction"):
      assertTrue(parse("sample", "?").map(part2) == Right(1L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day04.txt").map(barcodes =>
        assertTrue(part2(barcodes) == 1709L, barcodes.flatMap(_.cells).length == 20000)
      ),
  )
  end spec

end Day04Test

package aoc2024.day25

import aoc2024.util.AocError
import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example = """#####
                          |.####
                          |.####
                          |.####
                          |.#.#.
                          |.#...
                          |.....
                          |
                          |#####
                          |##.##
                          |.#.##
                          |...##
                          |...#.
                          |...#.
                          |.....
                          |
                          |.....
                          |#....
                          |#....
                          |#...#
                          |#.#.#
                          |#.###
                          |#####
                          |
                          |.....
                          |.....
                          |#.#..
                          |###..
                          |###.#
                          |###.#
                          |#####
                          |
                          |.....
                          |.....
                          |.....
                          |#....
                          |#.#..
                          |#.#.#
                          |#####""".stripMargin

  private val lockRows = Seq("#####", ".....", ".....", ".....", ".....", ".....", ".....")

  private val lockBlock = lockRows.mkString("\n")

  private val solidLock = Seq("#####", "#####", "#####", "#####", "#####", "#####", ".....")
    .mkString("\n")

  private val notchedKey = Seq(".....", "#....", ".....", ".....", ".....", ".....", "#####")
    .mkString("\n")

  private val solidKey = Seq(".....", "#####", "#####", "#####", "#####", "#####", "#####")
    .mkString("\n")

  private val invalidBoundary = Seq(".....", ".....", ".....", ".....", ".....", ".....", ".....")
    .mkString("\n")

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse - official example"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed == Right(Schematics(
          Seq(Schematic.Lock(Seq(0, 5, 3, 4, 3)), Schematic.Lock(Seq(1, 2, 0, 5, 3))),
          Seq(
            Schematic.Key(Seq(5, 0, 2, 1, 3)),
            Schematic.Key(Seq(4, 3, 4, 0, 2)),
            Schematic.Key(Seq(3, 0, 2, 0, 1)),
          ),
        ))
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n") == parse("sample", example))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one schematic"))
      )
    ,
    test("parse - unexpected blank line"):
      assertTrue(
        parse("sample", "#####\n\n.####") ==
          Left(AocError.ParseError("sample", "line 2: unexpected blank line"))
      )
    ,
    test("parse - incomplete schematic"):
      assertTrue(
        parse("sample", "#####\n.####") ==
          Left(AocError.ParseError("sample", "line 3: expected 7 schematic rows, found 2"))
      )
    ,
    test("parse - missing blank line between schematics"):
      assertTrue(
        parse("sample", lockBlock + "\n" + lockBlock) ==
          Left(AocError.ParseError("sample", "line 8: expected a blank line between schematics"))
      )
    ,
    test("parse - ragged row"):
      assertTrue(
        parse("sample", lockRows.updated(1, "####").mkString("\n")) ==
          Left(AocError.ParseError("sample", "line 2: row width 4 does not match 5"))
      )
    ,
    test("parse - invalid character"):
      assertTrue(
        parse("sample", lockRows.updated(1, "##..!").mkString("\n")) ==
          Left(AocError.ParseError("sample", "line 2: invalid schematic character '!' at column 5"))
      )
    ,
    test("parse - invalid boundary rows"):
      assertTrue(
        parse("sample", invalidBoundary) == Left(AocError.ParseError(
          "sample",
          "line 1: expected a lock (top filled, bottom empty) or a key (top empty, bottom filled)",
        ))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day25.txt").map(schematics =>
        assertTrue(schematics.locks.length == 250, schematics.keys.length == 250)
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day25-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day25-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(3))
    ,
    test("part1 - single fitting pair"):
      assertTrue(parse("sample", lockBlock + "\n\n" + solidKey).map(part1) == Right(1))
    ,
    test("part1 - overlapping column"):
      assertTrue(parse("sample", solidLock + "\n\n" + notchedKey).map(part1) == Right(0))
    ,
    test("part1 - real input"):
      readFile("inputs/Day25.txt").map(schematics => assertTrue(part1(schematics) == 3269)),
  )
  end spec

end Day25Test

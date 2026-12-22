package aoc2024.day04

import aoc2024.util.AocError
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example = """MMMSXXMASM
                          |MSAMXMSMSA
                          |AMXSXMAAMM
                          |MSAMASMSMX
                          |XMASAMXAMM
                          |XXAMMXXAMA
                          |SMSMSASXSS
                          |SAXAMASAAA
                          |MAMMMXMMMM
                          |MXMXAXMASX""".stripMargin

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse - official example"):
      assertTrue(
        parse("sample", example).map(search => search.grid.length -> search.grid.head.length) ==
          Right(10 -> 10)
      )
    ,
    test("parse - rejects empty input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected a non-empty word search"))
      )
    ,
    test("parse - rejects ragged rows"):
      assertTrue(
        parse("sample", "ABC\nAB") ==
          Left(AocError.ParseError("sample", "line 2: row width 2 does not match 3"))
      )
    ,
    test("parse - rejects invalid letters"):
      assertTrue(
        parse("sample", "AB1") ==
          Left(AocError.ParseError("sample", "line 1: invalid letter '1' at column 3"))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(18))
    ,
    test("readFile - real input"):
      readFile("inputs/Day04.txt").map(search => assertTrue(search.grid.nonEmpty))
    ,
    test("part1 - real input"):
      readFile("inputs/Day04.txt").map(search => assertTrue(part1(search) == 2536))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(9))
    ,
    test("part2 - real input"):
      readFile("inputs/Day04.txt").map(search => assertTrue(part2(search) == 1875)),
  )
  end spec

end Day04Test

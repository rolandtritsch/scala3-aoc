package aoc2023.day03

import aoc2023.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example = """467..114..
                          |...*......
                          |..35..633.
                          |......#...
                          |617*......
                          |.....+.58.
                          |..592.....
                          |......755.
                          |...$.*....
                          |.664.598..""".stripMargin

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - example grid"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.numbers.size) == Right(10),
        parsed.map(_.symbols) == Right(Seq(
          Position(1, 3),
          Position(3, 6),
          Position(4, 3),
          Position(5, 5),
          Position(8, 3),
          Position(8, 5),
        )),
        parsed.map(_.numbers.head) ==
          Right(EngineNumber(467, Seq(Position(0, 0), Position(0, 1), Position(0, 2)))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(4361))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one schematic line"))
      )
    ,
    test("parse - empty line"):
      assertTrue(
        parse("sample", "12..\n\n..*.") == Left(AocError.ParseError("sample", "line 2: empty line"))
      )
    ,
    test("parse - ragged line"):
      assertTrue(
        parse("sample", "12..\n..*") ==
          Left(AocError.ParseError("sample", "line 2: expected width 4 but found 3"))
      )
    ,
    test("parse - whitespace"):
      assertTrue(
        parse("sample", "12. \n..*.") ==
          Left(AocError.ParseError("sample", "line 1: unexpected whitespace at column 4"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day03.txt")
        .map(grid => assertTrue(grid.numbers.size == 1217, grid.symbols.size == 753))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day03-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day03-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(4361))
    ,
    test("part1 - no symbols"):
      assertTrue(parse("sample", "12..\n345.").map(part1) == Right(0))
    ,
    test("part1 - horizontal adjacency"):
      assertTrue(parse("sample", "12*4").map(part1) == Right(16))
    ,
    test("part1 - diagonal adjacency"):
      assertTrue(
        parse("sample", "1.\n.*").map(part1) == Right(1),
        parse("sample", "..\n*1").map(part1) == Right(1),
      )
    ,
    test("part1 - shared symbol"):
      assertTrue(parse("sample", "12*34").map(part1) == Right(46)),
  )
  end spec

end Day03Test

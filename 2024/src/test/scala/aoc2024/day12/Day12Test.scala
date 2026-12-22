package aoc2024.day12

import aoc2024.util.AocError
import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example1 = """AAAA
                           |BBCD
                           |BBCC
                           |EEEC""".stripMargin

  private val example2 = """OOOOO
                           |OXOXO
                           |OOOOO
                           |OXOXO
                           |OOOOO""".stripMargin

  private val example3 = """RRRRIICCFF
                           |RRRRIICCCF
                           |VVRRRCCFFF
                           |VVRCCCJFFF
                           |VVVVCJJCFE
                           |VVIVCCJJEE
                           |VVIIICJJEE
                           |MIIIIIJJEE
                           |MIIISIJEEE
                           |MMMISSJEEE""".stripMargin

  private val example4 = """EEEEE
                           |EXXXX
                           |EEEEE
                           |EXXXX
                           |EEEEE""".stripMargin

  private val example5 = """AAAAAA
                           |AAABBA
                           |AAABBA
                           |ABBAAA
                           |ABBAAA
                           |AAAAAA""".stripMargin

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse - example map"):
      val parsed = parse("sample", example1)
      assertTrue(
        parsed.map(_.plots.length) == Right(4),
        parsed.map(_.plots.headOption) == Right(Some(Seq('A', 'A', 'A', 'A'))),
        parsed.map(map => plantAt(map, Position(0, 0))) == Right(Some('A')),
        parsed.map(map => plantAt(map, Position(1, 1))) == Right(Some('B')),
        parsed.map(map => plantAt(map, Position(4, 0))) == Right(None),
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a non-empty map"))
      )
    ,
    test("parse - ragged rows"):
      assertTrue(
        parse("sample", "AAA\nAA") ==
          Left(AocError.ParseError("sample", "line 2: row width 2 does not match 3"))
      )
    ,
    test("parse - empty row"):
      assertTrue(
        parse("sample", "\nAAA") == Left(AocError.ParseError("sample", "line 1: empty map row"))
      )
    ,
    test("parse - invalid plant"):
      assertTrue(
        parse("sample", "A1A") ==
          Left(AocError.ParseError("sample", "line 1: invalid plant '1' at column 2"))
      )
    ,
    test("regions - example map"):
      assertTrue(
        parse("sample", example1)
          .map(map => regions(map).map(region => (region.plant, area(region)))) ==
          Right(Seq(('A', 4), ('B', 4), ('C', 4), ('D', 1), ('E', 3)))
      )
    ,
    test("perimeter - example map"):
      assertTrue(
        parse("sample", example1)
          .map(map => regions(map).map(region => (region.plant, perimeter(map, region)))) ==
          Right(Seq(('A', 10), ('B', 8), ('C', 10), ('D', 4), ('E', 8)))
      )
    ,
    test("part1 - official first example"):
      assertTrue(parse("sample", example1).map(part1) == Right(140L))
    ,
    test("part1 - official second example"):
      assertTrue(parse("sample", example2).map(part1) == Right(772L))
    ,
    test("part1 - official larger example"):
      assertTrue(parse("sample", example3).map(part1) == Right(1930L))
    ,
    test("sides - example map"):
      assertTrue(
        parse("sample", example1)
          .map(map => regions(map).map(region => (region.plant, sides(map, region)))) ==
          Right(Seq(('A', 4), ('B', 4), ('C', 8), ('D', 4), ('E', 4)))
      )
    ,
    test("part2 - official first example"):
      assertTrue(parse("sample", example1).map(part2) == Right(80L))
    ,
    test("part2 - official second example"):
      assertTrue(parse("sample", example2).map(part2) == Right(436L))
    ,
    test("part2 - official E-shaped example"):
      assertTrue(parse("sample", example4).map(part2) == Right(236L))
    ,
    test("part2 - official nested example"):
      assertTrue(parse("sample", example5).map(part2) == Right(368L))
    ,
    test("part2 - official larger example"):
      assertTrue(parse("sample", example3).map(part2) == Right(1206L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day12.txt")
        .map(map => assertTrue(map.plots.length == 140, map.plots.forall(_.length == 140)))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day12-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day12-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day12.txt").map(map => assertTrue(part1(map) == 1483212L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day12.txt").map(map => assertTrue(part2(map) == 897062L)),
  )
  end spec

end Day12Test

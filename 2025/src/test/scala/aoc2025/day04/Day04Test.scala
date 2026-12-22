package aoc2025.day04

import aoc2025.util.AocError
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example = """..@@.@@@@.
                          |@@@.@.@.@@
                          |@@@@@.@.@@
                          |@.@@@@..@.
                          |@@.@@@@.@@
                          |.@@@@@@@.@
                          |.@.@.@.@@@
                          |@.@@@.@@@@
                          |.@@@@@@@@.
                          |@.@.@@@.@.""".stripMargin

  private def diagramOf(rows: Seq[String]): Diagram =
    val rolls =
      for
        (row, r) <- rows.zipWithIndex
        (cell, c) <- row.zipWithIndex if cell == '@'
      yield Position(r, c)
    Diagram(rolls.toSet)
  end diagramOf

  private val fullBlock = diagramOf(Seq("@@@", "@@@", "@@@"))

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(diagramOf(example.linesIterator.toSeq)))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one diagram row"))
      )
    ,
    test("parse - invalid diagram cell"):
      assertTrue(
        parse("sample", "..@\n.@X\n") ==
          Left(AocError.ParseError("sample", "line 2: invalid diagram cell 'X'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day04.txt").map(diagram =>
        assertTrue(diagram.rolls.size == 12503, diagram.rolls.map(_.row).max == 137)
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day04-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day04-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("accessibleRolls - corners of a full block are reachable, centre and edges are not"):
      assertTrue(
        accessibleRolls(fullBlock) ==
          Set(Position(0, 0), Position(0, 2), Position(2, 0), Position(2, 2))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(13L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day04.txt").map(diagram => assertTrue(part1(diagram) == 1356L))
    ,
    test("part2 - full block removes every roll"):
      assertTrue(part2(fullBlock) == 9L)
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(43L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day04.txt").map(diagram => assertTrue(part2(diagram) == 8713L)),
  )
  end spec

end Day04Test

package aoc2024.day18

import aoc2024.util.AocError
import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val example = """5,4
                          |4,2
                          |4,5
                          |3,0
                          |2,1
                          |6,3
                          |2,4
                          |1,5
                          |0,6
                          |3,3
                          |2,6
                          |5,1
                          |1,2
                          |5,5
                          |2,5
                          |6,5
                          |1,4
                          |0,4
                          |6,4
                          |1,1
                          |6,1
                          |1,0
                          |0,5
                          |1,6
                          |2,0""".stripMargin

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse - example byte list"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.length) == Right(25),
        parsed.map(_.headOption) == Right(Some(Position(5, 4))),
        parsed.map(_.lastOption) == Right(Some(Position(2, 0))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(_.length) == Right(25))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one byte position"))
      )
    ,
    test("parse - malformed line"):
      assertTrue(
        parse("sample", "1,2\n3") == Left(AocError.ParseError("sample", "line 2: expected 'x,y'"))
      )
    ,
    test("parse - invalid coordinate"):
      assertTrue(
        parse("sample", "1,x") ==
          Left(AocError.ParseError("sample", "line 1: invalid y coordinate 'x'"))
      )
    ,
    test("parse - out of bounds coordinate"):
      assertTrue(
        parse("sample", "71,0") ==
          Left(AocError.ParseError("sample", "line 1: x coordinate 71 out of bounds"))
      )
    ,
    test("parse - empty line"):
      assertTrue(
        parse("sample", "1,2\n\n3,4") ==
          Left(AocError.ParseError("sample", "line 2: expected 'x,y'"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day18.txt")
        .map(space => assertTrue(space.size == 71, space.bytes.length == 3450))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day18-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day18-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(
        parse("sample", example).map(bytes => shortestPath(MemorySpace(7, bytes), 12)) ==
          Right(Some(22))
      )
    ,
    test("shortestPath - blocked corridor"):
      assertTrue(shortestPath(MemorySpace(2, Seq(Position(1, 0), Position(0, 1))), 2) == None)
    ,
    test("part2 - official example"):
      assertTrue(
        parse("sample", example).map(bytes => part2(MemorySpace(7, bytes))) ==
          Right(Some(Position(6, 1)))
      )
    ,
    test("part2 - no blocking byte"):
      assertTrue(part2(MemorySpace(2, Seq(Position(1, 0)))) == None)
    ,
    test("part1 - real input"):
      readFile("inputs/Day18.txt").map(space => assertTrue(part1(space) == Some(318)))
    ,
    test("part2 - real input"):
      readFile("inputs/Day18.txt").map(space => assertTrue(part2(space) == Some(Position(56, 29)))),
  )
  end spec

end Day18Test

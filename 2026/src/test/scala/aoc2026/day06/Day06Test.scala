package aoc2026.day06

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day06Test extends ZIOSpecDefault:

  private val example = """7-8
                          |6-9,8
                          |1-4,6
                          |5-7,6,2
                          |9-2,4
                          |3-1
                          |8-3""".stripMargin

  private val exampleConnections = Seq(
    Connection(lightId(7), lightId(8)),
    Connection(lightId(6), lightId(9)),
    Connection(lightId(6), lightId(8)),
    Connection(lightId(1), lightId(4)),
    Connection(lightId(1), lightId(6)),
    Connection(lightId(5), lightId(7)),
    Connection(lightId(5), lightId(6)),
    Connection(lightId(5), lightId(2)),
    Connection(lightId(9), lightId(2)),
    Connection(lightId(9), lightId(4)),
    Connection(lightId(3), lightId(1)),
    Connection(lightId(8), lightId(3)),
  )

  private val reversed = Map(lightId(1) -> Set(lightId(2)), lightId(2) -> Set(lightId(1)))

  def spec: Spec[Any, Any] = suite("Day06")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(Wiring(exampleConnections)))
    ,
    test("parse - blank lines and surrounding whitespace are ignored"):
      assertTrue(
        parse("sample", " 7-8 \n\n\t\n8-3\n") ==
          Right(Wiring(Seq(Connection(lightId(7), lightId(8)), Connection(lightId(8), lightId(3)))))
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", " \n\n") ==
          Left(AocError.ParseError("sample", "expected at least one connection"))
      )
    ,
    test("parse - line without a dash"):
      assertTrue(
        parse("sample", "7") ==
          Left(AocError.ParseError("sample", "line 1: expected light-neighbours, got '7'"))
      )
    ,
    test("parse - line with two dashes"):
      assertTrue(
        parse("sample", "7-8-9") ==
          Left(AocError.ParseError("sample", "line 1: expected light-neighbours, got '7-8-9'"))
      )
    ,
    test("parse - empty neighbour list"):
      assertTrue(
        parse("sample", "7-") ==
          Left(AocError.ParseError("sample", "line 1: expected at least one neighbour"))
      )
    ,
    test("parse - empty neighbour in the middle"):
      assertTrue(
        parse("sample", "7-8,,9") ==
          Left(AocError.ParseError("sample", "line 1: invalid light ID ''"))
      )
    ,
    test("parse - invalid light ID"):
      assertTrue(
        parse("sample", "x-8") ==
          Left(AocError.ParseError("sample", "line 1: invalid light ID 'x'"))
      )
    ,
    test("parse - invalid neighbour"):
      assertTrue(
        parse("sample", "7-8,x") ==
          Left(AocError.ParseError("sample", "line 1: invalid light ID 'x'"))
      )
    ,
    test("parse - negative light ID"):
      assertTrue(
        parse("sample", "-7-8") ==
          Left(AocError.ParseError("sample", "line 1: expected light-neighbours, got '-7-8'"))
      )
    ,
    test("parse - line number counts blank lines"):
      assertTrue(
        parse("sample", "7-8\n\nx-9") ==
          Left(AocError.ParseError("sample", "line 3: invalid light ID 'x'"))
      )
    ,
    test("adjacency - a wire joins both lights"):
      assertTrue(adjacency(Wiring(Seq(Connection(lightId(1), lightId(2))))) == reversed)
    ,
    test("adjacency - repeated and reversed connections collapse"):
      assertTrue(
        adjacency(Wiring(Seq(
          Connection(lightId(1), lightId(2)),
          Connection(lightId(2), lightId(1)),
          Connection(lightId(1), lightId(2)),
        ))) == reversed
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).flatMap(part1) == Right(lightId(6)))
    ,
    test("part1 - three lights in a row"):
      assertTrue(parse("sample", "1-2\n2-3").flatMap(part1) == Right(lightId(2)))
    ,
    test("part1 - single wire has no unique middle light"):
      assertTrue(
        parse("sample", "1-2").flatMap(part1) ==
          Left(AocError.ValidationError("expected one middle light, found 2"))
      )
    ,
    test("part1 - disconnected wiring"):
      assertTrue(
        parse("sample", "1-2\n3-4").flatMap(part1) ==
          Left(AocError.ValidationError("the wiring does not connect every light"))
      )
    ,
    test("part1 - wiring without lights"):
      assertTrue(
        part1(Wiring(Seq.empty)) == Left(AocError.ValidationError("the wiring has no lights"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day06.txt").map(wiring =>
        assertTrue(wiring.connections.length == 3280, adjacency(wiring).size == 1681)
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day06-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day06-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day06.txt").map(wiring => assertTrue(part1(wiring) == Right(lightId(1072))))
    ,
    test("layOut - official example"):
      assertTrue(
        parse("sample", example).flatMap(layOut).map(layout =>
          layout.positions.get(lightId(6)) == Some(Coordinate(1, 1)) &&
            layout.positions.values.toSet.size == 9
        ) == Right(true)
      )
    ,
    test("layOut - wiring that is not a grid"):
      assertTrue(
        parse("sample", "1-2\n2-3").flatMap(layOut) ==
          Left(AocError.ValidationError("expected four corner lights, found 1"))
      )
    ,
    test("layOut - disconnected wiring"):
      assertTrue(
        parse("sample", "1-2\n2-3\n3-4\n4-1\n5-6").flatMap(layOut) ==
          Left(AocError.ValidationError("the wiring does not connect every light"))
      )
    ,
    test("part2 - official example"):
      assertTrue(
        parse("sample", example).flatMap(wiring =>
          part2(
            wiring,
            Seq(
              Placement(lightId(1), Coordinate(11, 20)),
              Placement(lightId(2), Coordinate(10, 22)),
              Placement(lightId(3), Coordinate(12, 20)),
            ),
            lightId(7),
          )
        ) == Right(Coordinate(12, 22))
      )
    ,
    test("part2 - placed light is not in the wiring"):
      assertTrue(
        parse("sample", example).flatMap(wiring =>
          part2(wiring, Seq(Placement(lightId(42), Coordinate(11, 20))), lightId(7))
        ) == Left(AocError.ValidationError("light 42 is not in the wiring"))
      )
    ,
    test("part2 - placements that do not match the wiring"):
      assertTrue(
        parse("sample", example).flatMap(wiring =>
          part2(
            wiring,
            Seq(Placement(lightId(1), Coordinate(0, 0)), Placement(lightId(2), Coordinate(0, 0))),
            lightId(7),
          )
        ) == Left(AocError.ValidationError("the placed lights do not match the wiring"))
      )
    ,
    test("part2 - placements that leave the orientation open"):
      assertTrue(
        parse("sample", example).flatMap(wiring =>
          part2(wiring, Seq(Placement(lightId(1), Coordinate(0, 0))), lightId(7))
        ) == Left(AocError.ValidationError("the placed lights leave 8 orientations"))
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day06.txt").map(wiring =>
        assertTrue(part2(wiring, referencePlacements, targetLight) == Right(Coordinate(31, 38)))
      ),
  )
  end spec

end Day06Test

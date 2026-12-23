package aoc2026.day07

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example = """A is at 10606,13707
                          |B is +17,-161 from A
                          |C is -91,+60 from D
                          |E is at 10379,13888
                          |G is +0,-0 from H
                          |SHOVEL is between F and C
                          |F is at 9960,13817
                          |D is between E and B""".stripMargin

  private val examplePuzzle = Puzzle(Seq(
    Instruction.At(locationName("A"), Position(10606, 13707)),
    Instruction.OffsetFrom(locationName("B"), Offset(17, -161), locationName("A")),
    Instruction.OffsetFrom(locationName("C"), Offset(-91, 60), locationName("D")),
    Instruction.At(locationName("E"), Position(10379, 13888)),
    Instruction.OffsetFrom(locationName("G"), Offset(0, 0), locationName("H")),
    Instruction.Between(locationName("SHOVEL"), locationName("F"), locationName("C")),
    Instruction.At(locationName("F"), Position(9960, 13817)),
    Instruction.Between(locationName("D"), locationName("E"), locationName("B")),
  ))

  private def resolved(input: String): Either[AocError, Map[LocationName, Position]] =
    parse("sample", input).map(puzzle => resolve(puzzle.instructions))

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(examplePuzzle))
    ,
    test("parse - blank lines are ignored"):
      assertTrue(
        parse("sample", "  \n\nA is at 1,2\n\t\n") ==
          Right(Puzzle(Seq(Instruction.At(locationName("A"), Position(1, 2)))))
      )
    ,
    test("parse - optional positive signs"):
      assertTrue(
        parse("sample", "A is at +1,-2") ==
          Right(Puzzle(Seq(Instruction.At(locationName("A"), Position(1, -2)))))
      )
    ,
    test("parse - offset without a plus sign"):
      assertTrue(
        parse("sample", "B is 1,2 from A") == Right(
          Puzzle(Seq(Instruction.OffsetFrom(locationName("B"), Offset(1, 2), locationName("A"))))
        )
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", " \n") ==
          Left(AocError.ParseError("sample", "expected at least one instruction"))
      )
    ,
    test("parse - unexpected instruction"):
      assertTrue(
        parse("sample", "A is near B") ==
          Left(AocError.ParseError("sample", "line 1: unexpected instruction 'A is near B'"))
      )
    ,
    test("parse - malformed between instruction"):
      assertTrue(
        parse("sample", "SHOVEL between F and C") == Left(
          AocError.ParseError("sample", "line 1: unexpected instruction 'SHOVEL between F and C'")
        )
      )
    ,
    test("parse - invalid location name"):
      assertTrue(
        parse("sample", "a is at 1,2") ==
          Left(AocError.ParseError("sample", "line 1: invalid location name 'a'"))
      )
    ,
    test("parse - invalid origin name"):
      assertTrue(
        parse("sample", "B is +1,+2 from a") ==
          Left(AocError.ParseError("sample", "line 1: invalid location name 'a'"))
      )
    ,
    test("parse - coordinate without a comma"):
      assertTrue(
        parse("sample", "A is at 1") ==
          Left(AocError.ParseError("sample", "line 1: expected x,y coordinates, got '1'"))
      )
    ,
    test("parse - too many coordinate parts"):
      assertTrue(
        parse("sample", "B is 1,2,3 from A") ==
          Left(AocError.ParseError("sample", "line 1: expected x,y coordinates, got '1,2,3'"))
      )
    ,
    test("parse - invalid coordinate number"):
      assertTrue(
        parse("sample", "A is at x,2") ==
          Left(AocError.ParseError("sample", "line 1: invalid number 'x'"))
      )
    ,
    test("parse - lone sign is invalid"):
      assertTrue(
        parse("sample", "A is at +,2") ==
          Left(AocError.ParseError("sample", "line 1: invalid number '+'"))
      )
    ,
    test("parse - line number counts blank lines"):
      assertTrue(
        parse("sample", "A is at 1,2\n\nB is bad") ==
          Left(AocError.ParseError("sample", "line 3: unexpected instruction 'B is bad'"))
      )
    ,
    test("resolve - offset forward and reverse"):
      assertTrue(
        resolved("A is +1,+2 from B\nB is at 10,20") ==
          Right(Map(locationName("A") -> Position(11, 22), locationName("B") -> Position(10, 20))),
        resolved("A is +1,+2 from B\nA is at 11,22") ==
          Right(Map(locationName("A") -> Position(11, 22), locationName("B") -> Position(10, 20))),
      )
    ,
    test("resolve - midpoint from both endpoints"):
      assertTrue(
        resolved("M is between A and B\nA is at 10,20\nB is at 20,30") == Right(Map(
          locationName("A") -> Position(10, 20),
          locationName("B") -> Position(20, 30),
          locationName("M") -> Position(15, 25),
        ))
      )
    ,
    test("resolve - endpoint from midpoint and other endpoint"):
      assertTrue(
        resolved("M is between A and B\nM is at 5,5\nB is at 7,9") == Right(Map(
          locationName("A") -> Position(3, 1),
          locationName("B") -> Position(7, 9),
          locationName("M") -> Position(5, 5),
        ))
      )
    ,
    test("resolve - non-integral midpoint is skipped"):
      assertTrue(
        resolved("M is between A and B\nA is at 0,0\nB is at 1,0") ==
          Right(Map(locationName("A") -> Position(0, 0), locationName("B") -> Position(1, 0)))
      )
    ,
    test("resolve - component without an absolute position stays unresolved"):
      assertTrue(resolved("X is +1,+1 from Y") == Right(Map.empty))
    ,
    test("resolve - empty instruction list"):
      assertTrue(resolve(Seq.empty) == Map.empty)
    ,
    test("part1 - official example"):
      assertTrue(part1(examplePuzzle) == Right(Position(10185, 13797)))
    ,
    test("part1 - missing SHOVEL"):
      assertTrue(
        parse("sample", "A is at 1,2").flatMap(part1) ==
          Left(AocError.ValidationError("could not resolve the SHOVEL's coordinates"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day07.txt").map(puzzle => assertTrue(puzzle.instructions.length == 799))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day07-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day07-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day07.txt")
        .map(puzzle => assertTrue(part1(puzzle) == Right(Position(17517, 15487))))
    ,
    test("part2 - official example has no X"):
      assertTrue(
        part2(examplePuzzle) ==
          Left(AocError.ValidationError("could not resolve the X's coordinates"))
      )
    ,
    test("part2 - X between two known locations"):
      assertTrue(
        parse("sample", "A is at 0,0\nB is at 4,6\nX is between A and B").flatMap(part2) ==
          Right(Position(2, 3))
      )
    ,
    test("part2 - X fixed only by combining midpoint equations"):
      assertTrue(
        parse(
          "sample",
          "A is at 0,0\nB is at 6,0\nP is between A and Q\nQ is between B and P\nX is between P and Q",
        ).flatMap(part2) == Right(Position(3, 0))
      )
    ,
    test("part2 - X underdetermined by its equations"):
      assertTrue(
        parse("sample", "A is at 0,0\nX is between A and B").flatMap(part2) ==
          Left(AocError.ValidationError("could not resolve the X's coordinates"))
      )
    ,
    test("part2 - X at whole coordinates only"):
      assertTrue(
        parse("sample", "A is at 0,0\nB is at 1,0\nX is between A and B").flatMap(part2) ==
          Left(AocError.ValidationError("could not resolve the X's coordinates"))
      )
    ,
    test("part2 - contradictory instructions"):
      assertTrue(
        parse(
          "sample",
          "A is at 1,1\nB is at 3,3\nC is at 5,5\nM is between A and B\nM is between A and C\nX is between M and A",
        ).flatMap(part2) == Left(AocError.ValidationError("could not resolve the X's coordinates"))
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day07.txt")
        .map(puzzle => assertTrue(part2(puzzle) == Right(Position(15699, 13150)))),
  )
  end spec

end Day07Test

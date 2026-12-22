package aoc2025.day08

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example = """162,817,812
                          |57,618,57
                          |906,360,560
                          |592,479,940
                          |352,342,300
                          |466,668,158
                          |542,29,236
                          |431,825,988
                          |739,650,466
                          |52,470,668
                          |216,146,977
                          |819,987,18
                          |117,168,530
                          |805,96,715
                          |346,949,466
                          |970,615,88
                          |941,993,340
                          |862,61,35
                          |984,92,344
                          |425,690,689""".stripMargin

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse - tiny box"):
      assertTrue(parse("sample", "1,2,3") == Right(Playground(Seq(JunctionBox(1, 2, 3)))))
    ,
    test("parse - negative coordinates"):
      assertTrue(parse("sample", "-1,2,-3") == Right(Playground(Seq(JunctionBox(-1, 2, -3)))))
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.boxes.length) == Right(20))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one junction box"))
      )
    ,
    test("parse - wrong component count"):
      assertTrue(
        parse("sample", "1,2") ==
          Left(AocError.ParseError("sample", "line 1: expected X,Y,Z coordinates, got '1,2'"))
      )
    ,
    test("parse - invalid coordinate"):
      assertTrue(
        parse("sample", "1,x,3") ==
          Left(AocError.ParseError("sample", "line 1: invalid coordinate 'x'"))
      )
    ,
    test("parse - empty coordinate"):
      assertTrue(
        parse("sample", "1,,3") ==
          Left(AocError.ParseError("sample", "line 1: invalid coordinate ''"))
      )
    ,
    test("parse - out of range coordinate"):
      assertTrue(
        parse("sample", "99999999999,0,0") ==
          Left(AocError.ParseError("sample", "line 1: coordinate '99999999999' out of range"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day08.txt").map(playground => assertTrue(playground.boxes.length == 1000))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day08-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day08-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("largestProduct - official example"):
      assertTrue(
        parse("sample", example).map(playground => largestProduct(playground, 10)) == Right(40L)
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day08.txt").map(playground => assertTrue(part1(playground) == 90036L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).flatMap(part2) == Right(25272L))
    ,
    test("part2 - single box is rejected"):
      assertTrue(
        part2(Playground(Seq(JunctionBox(1, 2, 3)))) ==
          Left(AocError.ValidationError("expected at least two junction boxes to connect"))
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day08.txt")
        .map(playground => assertTrue(part2(playground) == Right(6083499488L))),
  )
  end spec

end Day08Test

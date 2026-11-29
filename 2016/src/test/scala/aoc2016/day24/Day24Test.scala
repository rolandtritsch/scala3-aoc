package aoc2016.day24

import aoc2016.util.AocError
import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val officialExample = """###########
                                  |#0.1.....2#
                                  |#.#######.#
                                  |#4.......3#
                                  |###########""".stripMargin

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse - maps the official example to cells and ordered landmarks"):
      assertTrue(
        parse("sample", officialExample)
          .map(input => (input.landmarks, input.cells.size, input.cells.head.size)) == Right((
          Vector(
            Landmark(0, Coordinate(1, 1)),
            Landmark(1, Coordinate(1, 3)),
            Landmark(2, Coordinate(1, 9)),
            Landmark(3, Coordinate(3, 9)),
            Landmark(4, Coordinate(3, 1)),
          ),
          5,
          11,
        ))
      )
    ,
    test("parse - rejects an empty layout"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects ragged rows and unknown tiles"):
      assertTrue(Seq("###\n#0#\n##", "#0x2#").forall(input => parse("sample", input).isLeft))
    ,
    test("parse - rejects a missing start or non-contiguous labels"):
      assertTrue(Seq("1.2", "0.2").forall(input => parse("sample", input).isLeft))
    ,
    test("parse - reports the offending line"):
      assertTrue(parse("sample", "#0.#\n###").left.exists {
        case AocError.ParseError("sample", message) => message.contains("line 2")
        case _                                      => false
      })
    ,
    test("part1 - official example takes 14 steps"):
      assertTrue(parse("sample", officialExample).map(part1) == Right(Some(14)))
    ,
    test("part1 - a single landmark needs no steps"):
      assertTrue(parse("sample", "#0#").map(part1) == Right(Some(0)))
    ,
    test("part2 - official example returns to the start in 20 steps"):
      assertTrue(parse("sample", officialExample).map(part2) == Right(Some(20)))
    ,
    test("part2 - a single landmark needs no steps"):
      assertTrue(parse("sample", "#0#").map(part2) == Right(Some(0)))
    ,
    test("readFile and part1 - personal input"):
      readFile("inputs/Day24.txt").map(input => assertTrue(part1(input) == Some(456)))
    ,
    test("readFile and part2 - personal input"):
      readFile("inputs/Day24.txt").map(input => assertTrue(part2(input) == Some(704))),
  )

  end spec

end Day24Test

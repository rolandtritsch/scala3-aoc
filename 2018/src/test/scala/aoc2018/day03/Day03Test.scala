package aoc2018.day03

import aoc2018.util.AocError
import zio.test.*

object Day03Test extends ZIOSpecDefault:

  private val example = """#1 @ 1,3: 4x4
                          |#2 @ 3,1: 4x4
                          |#3 @ 5,5: 2x2
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day03")(
    test("parse - rejects malformed claims"):
      assertTrue(
        Seq(
          "not a claim",
          "#abc @ 1,3: 4x4",
          "#1 @ -1,3: 4x4",
          "#1 @ 1,3: 0x4",
          "#1 @ 1,3: 4x0",
          "#1 @ 2147483648,3: 4x4",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - rejects an empty claim list"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right(4))
    ,
    test("part2 - example"):
      assertTrue(parse("sample", example).map(part2) == Right(3))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day03.txt").map(claims => assertTrue(part1(claims) == 103806))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day03.txt").map(claims => assertTrue(part2(claims) == 625))
    ,
    test("readFile - rejects malformed line with location"):
      readFile("inputs/Day03Invalid.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.ParseError("inputs/Day03Invalid.txt", message) => message.contains("line 2")
          case _                                                       => false
        })
      ),
  )
  end spec

end Day03Test

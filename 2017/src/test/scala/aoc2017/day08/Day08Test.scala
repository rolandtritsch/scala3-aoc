package aoc2017.day08

import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val part1Answer = 4163

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid instructions"):
      val input = "b inc 5 if a > 1\na inc 1 if b < 5"
      assertTrue(
        parse("sample", input).map(_.instructions.map(_.target)) == Right(Vector("b", "a"))
      )
    ,
    test("part1 - example from problem"):
      val example = """b inc 5 if a > 1
                      |a inc 1 if b < 5
                      |c dec -10 if a >= 1
                      |c inc -20 if c == 10""".stripMargin
      val input = parse("example", example).toOption.get
      assertTrue(part1(input) == 1)
    ,
    test("part1 - real input"):
      readFile("inputs/Day08.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day08Test

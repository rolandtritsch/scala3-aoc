package aoc2022.day18

import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val example = """2,2,2
                          |1,2,2
                          |3,2,2
                          |2,1,2
                          |2,3,2
                          |2,2,1
                          |2,2,3
                          |2,2,4
                          |2,2,6
                          |1,2,5
                          |3,2,5
                          |2,1,5
                          |2,3,5""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse reads the official example cubes"):
      assertTrue(parsed(example).exists(_.cubes.size == 13))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a malformed line")(assertTrue(parse("test", "2,2").isLeft)),
    test("parse rejects a non-numeric coordinate")(assertTrue(parse("test", "2,x,2").isLeft)),
    test("parse rejects a duplicate cube")(assertTrue(parse("test", "1,1,1\n1,1,1").isLeft)),
    test("part1 matches the two-cube example"):
      assertTrue(parsed("1,1,1\n2,1,1").map(part1) == Some(10L))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(64L))
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day18.txt") yield assertTrue(part1(input) == 4340L)
    ,
    test("part2 matches a single cube"):
      assertTrue(parsed("1,1,1").map(part2) == Some(6L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(58L))
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day18.txt") yield assertTrue(part2(input) == 2468L),
  )
  end spec

end Day18Test

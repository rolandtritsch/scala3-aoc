package aoc2021.day09

import zio.test.*

object Day09Test extends ZIOSpecDefault:

  private val example = """2199943210
                          |3987894921
                          |9856789892
                          |8767896789
                          |9899965678""".stripMargin

  def spec: Spec[Any, Any] = suite("Day09")(
    test("parse reads the official example shape"):
      val shape = parse("test", example).toOption.map(_.heightmap.rows.map(_.length))
      assertTrue(shape == Some(Seq(10, 10, 10, 10, 10)))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a non-digit height"):
      assertTrue(parse("test", "2199\n39a9").isLeft)
    ,
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "2199\n39878").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 15))
    ,
    test("part2 matches the official example"):
      assertTrue(
        parse("test", example).toOption.flatMap(input => part2(input).toOption) == Some(1134L)
      )
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day09.txt")
        result = part1(input)
      yield assertTrue(result == 500)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day09.txt")
        result = part2(input)
      yield assertTrue(result == Right(970200L)),
  )
  end spec

end Day09Test

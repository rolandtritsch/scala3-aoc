package aoc2022.day14

import zio.test.*

object Day14Test extends ZIOSpecDefault:

  private val example = """498,4 -> 498,6 -> 496,6
                          |503,4 -> 502,4 -> 502,9 -> 494,9""".stripMargin

  private def parsed(input: String): Option[RockScan] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day14")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(scan =>
        scan.rocks.size == 20 && scan.rocks.contains(Point(498, 4)) &&
          scan.rocks.contains(Point(496, 6)) && scan.rocks.contains(Point(494, 9)) &&
          scan.rocks.contains(Point(503, 4))
      ))
    ,
    test("parse accepts a trailing newline")(assertTrue(parse("test", s"$example\n").isRight)),
    test("parse rejects an empty path")(assertTrue(parse("test", " \n").isLeft)),
    test("parse rejects a malformed coordinate")(assertTrue(parse("test", "1,2 -> nope,4").isLeft)),
    test("parse rejects a diagonal segment")(assertTrue(parse("test", "1,2 -> 3,4").isLeft)),
    test("parse rejects a negative coordinate")(assertTrue(parse("test", "-1,2 -> 1,2").isLeft)),
    test("part1 matches the official example")(assertTrue(parsed(example).map(part1) == Some(24))),
    test("part2 matches the official example")(assertTrue(parsed(example).map(part2) == Some(93))),
    test("real input: part1"):
      for
        scan <- readFile("inputs/Day14.txt")
        result = part1(scan)
      yield assertTrue(result == 961)
    ,
    test("real input: part2"):
      for
        scan <- readFile("inputs/Day14.txt")
        result = part2(scan)
      yield assertTrue(result == 26375),
  )
  end spec

end Day14Test

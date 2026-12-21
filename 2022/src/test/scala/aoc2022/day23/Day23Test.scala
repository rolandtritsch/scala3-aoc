package aoc2022.day23

import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example = """..............
                          |..............
                          |.......#......
                          |.....###.#....
                          |...#...#.#....
                          |....#...##....
                          |...#.###......
                          |...##.#.##....
                          |....#..#......
                          |..............
                          |..............
                          |..............""".stripMargin

  private val small = """.....
                        |..##.
                        |..#..
                        |.....
                        |..##.
                        |.....""".stripMargin

  private def parsed(input: String): Option[Seq[Position]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse reads the official example Elf positions"):
      assertTrue(parsed(example).exists(_.size == 22))
    ,
    test("parse reads the smaller example Elf positions"):
      assertTrue(parsed(small).contains(
        Seq(Position(1, 2), Position(1, 3), Position(2, 2), Position(4, 2), Position(4, 3))
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects an empty row")(assertTrue(parse("test", "##\n\n##").isLeft)),
    test("parse rejects ragged rows"):
      assertTrue(parse("test", "##\n#").isLeft)
    ,
    test("parse rejects an invalid character"):
      assertTrue(parse("test", "##\n#x").isLeft)
    ,
    test("parse rejects a scan with no elves"):
      assertTrue(parse("test", "..\n..").isLeft)
    ,
    test("round one matches the smaller example"):
      assertTrue(
        parsed(small).map(elves => simulate(elves, 1)) ==
          Some(Set(Position(0, 2), Position(0, 3), Position(2, 2), Position(3, 3), Position(4, 2)))
      )
    ,
    test("round two matches the smaller example"):
      assertTrue(
        parsed(small).map(elves => simulate(elves, 2)) ==
          Some(Set(Position(1, 2), Position(1, 3), Position(2, 1), Position(3, 4), Position(5, 2)))
      )
    ,
    test("round three matches the smaller example"):
      assertTrue(
        parsed(small).map(elves => simulate(elves, 3)) ==
          Some(Set(Position(0, 2), Position(1, 4), Position(2, 0), Position(3, 4), Position(5, 2)))
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(110))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(20))
    ,
    test("real input: part1"):
      for elves <- readFile("inputs/Day23.txt") yield assertTrue(part1(elves) == Some(3800))
    ,
    test("real input: part2"):
      for elves <- readFile("inputs/Day23.txt") yield assertTrue(part2(elves) == 916),
  )
  end spec

end Day23Test

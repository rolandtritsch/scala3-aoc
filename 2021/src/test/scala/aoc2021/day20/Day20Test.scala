package aoc2021.day20

import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val exampleAlgorithm =
    """..#.#..#####.#.#.#.###.##.....###.##.#..###.####..#####..#....#..#..##..##
      |#..######.###...####..#..#####..##..#.#####...##.#.#..#.##..#.#......#.###
      |.######.###.####...#.##.##..#..#..#####.....#.#....###..#.##......#.....#.
      |.#..#..##..#...##.######.####.####.#.#...#.......#..#.#.#...####.##.#.....
      |.#..#...##.#.##..#...##.#.##..###.#......#.#.......#.#.#.####.###.##...#..
      |...####.#..#..#.##.#....##..#.####....##...##..#...#......#.#.......#.....
      |..##..####..#...#.#.#...##..#.#..###..#####........#..####......#..#""".stripMargin

  private val exampleImage = """#..#.
                               |#....
                               |##..#
                               |..#..
                               |..###""".stripMargin

  private val example = s"$exampleAlgorithm\n\n$exampleImage"

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse accepts the official example and indexes the algorithm by its 9-bit window"):
      assertTrue(parse("test", example).toOption.exists { input =>
        input.algorithm.entries.length == 512 && input.algorithm.lookup(34) == Pixel.Light
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts an algorithm given on one line"):
      assertTrue(parse("test", s"$exampleAlgorithm\n\n$exampleImage\n").isRight)
    ,
    test("parse rejects an algorithm that is not 512 entries"):
      assertTrue(parse("test", ".#.\n\n#").isLeft)
    ,
    test("parse rejects an invalid algorithm symbol"):
      assertTrue(parse("test", s"${exampleAlgorithm.dropRight(1)}x\n\n#").isLeft)
    ,
    test("parse rejects a missing image"):
      assertTrue(parse("test", s"$exampleAlgorithm\n\n").isLeft)
    ,
    test("parse rejects an invalid image symbol"):
      assertTrue(parse("test", s"$exampleAlgorithm\n\n#x\n.#").isLeft)
    ,
    test("parse rejects image rows of different lengths"):
      assertTrue(parse("test", s"$exampleAlgorithm\n\n#..\n.#").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).flatMap(part1) == Right(35))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).flatMap(part2) == Right(3351))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day20.txt")
        result = part1(input)
      yield assertTrue(result == Right(5400))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day20.txt")
        result = part2(input)
      yield assertTrue(result == Right(18989)),
  )
  end spec

end Day20Test

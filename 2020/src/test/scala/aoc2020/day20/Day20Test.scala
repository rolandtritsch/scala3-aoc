package aoc2020.day20

import aoc2020.util.AocError
import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val example: String = """Tile 2311:
                                  |..##.#..#.
                                  |##..#.....
                                  |#...##..#.
                                  |####.#...#
                                  |##.##.###.
                                  |##...#.###
                                  |.#.#.#..##
                                  |..#....#..
                                  |###...#.#.
                                  |..###..###
                                  |
                                  |Tile 1951:
                                  |#.##...##.
                                  |#.####...#
                                  |.....#..##
                                  |#...######
                                  |.##.#....#
                                  |.###.#####
                                  |###.##.##.
                                  |.###....#.
                                  |..#.#..#.#
                                  |#...##.#..
                                  |
                                  |Tile 1171:
                                  |####...##.
                                  |#..##.#..#
                                  |##.#..#.#.
                                  |.###.####.
                                  |..###.####
                                  |.##....##.
                                  |.#...####.
                                  |#.##.####.
                                  |####..#...
                                  |.....##...
                                  |
                                  |Tile 1427:
                                  |###.##.#..
                                  |.#..#.##..
                                  |.#.##.#..#
                                  |#.#.#.##.#
                                  |....#...##
                                  |...##..##.
                                  |...#.#####
                                  |.#.####.#.
                                  |..#..###.#
                                  |..##.#..#.
                                  |
                                  |Tile 1489:
                                  |##.#.#....
                                  |..##...#..
                                  |.##..##...
                                  |..#...#...
                                  |#####...#.
                                  |#..#.#.#.#
                                  |...#.#.#..
                                  |##.#...##.
                                  |..##.##.##
                                  |###.##.#..
                                  |
                                  |Tile 2473:
                                  |#....####.
                                  |#..#.##...
                                  |#.##..#...
                                  |######.#.#
                                  |.#...#.#.#
                                  |.#########
                                  |.###.#..#.
                                  |########.#
                                  |##...##.#.
                                  |..###.#.#.
                                  |
                                  |Tile 2971:
                                  |..#.#....#
                                  |#...###...
                                  |#.#.###...
                                  |##.##..#..
                                  |.#####..##
                                  |.#..####.#
                                  |#..#.#..#.
                                  |..####.###
                                  |..#.#.###.
                                  |...#.#.#.#
                                  |
                                  |Tile 2729:
                                  |...#.#.#.#
                                  |####.#....
                                  |..#.#.....
                                  |....#..#.#
                                  |.##..##.#.
                                  |.#.####...
                                  |####.#.#..
                                  |##.####...
                                  |##..#.##..
                                  |#.##...##.
                                  |
                                  |Tile 3079:
                                  |#.#.#####.
                                  |.#..######
                                  |..#.......
                                  |######....
                                  |####.#..#.
                                  |.#...#.##.
                                  |#.#####.##
                                  |..#.###...
                                  |..#.......
                                  |..#.###...
                                  |""".stripMargin

  def spec: Spec[Any, AocError] = suite("Day20")(
    test("parse reads the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(_.tiles.length == 9))
    },
    test("parse ignores surrounding blank lines") {
      val parsed = parse("test", s"\n\n$example\n\n")
      assertTrue(parsed.toOption.exists(_.tiles.length == 9))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects a malformed header")(assertTrue(parse("test", "Tile abc:\n##\n##").isLeft)),
    test("parse rejects a non-square tile")(assertTrue(parse("test", "Tile 1:\n###\n..").isLeft)),
    test("parse rejects invalid grid characters") {
      assertTrue(parse("test", "Tile 1:\n#x\n##").isLeft)
    },
    test("parse rejects duplicate tile IDs") {
      assertTrue(parse("test", "Tile 1:\n##\n##\n\nTile 1:\n..\n..").isLeft)
    },
    test("parse rejects tiles of different sizes") {
      assertTrue(parse("test", "Tile 1:\n##\n##\n\nTile 2:\n...\n...\n...").isLeft)
    },
    test("parse rejects a non-square tile count") {
      assertTrue(parse("test", "Tile 1:\n##\n##\n\nTile 2:\n..\n..").isLeft)
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 20899048083289L))
    },
    test("part2 matches the official example") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.flatMap(part2) == Some(273))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day20.txt")
        result = part1(input)
      yield assertTrue(result == 45079100979683L)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day20.txt")
        result = part2(input)
      yield assertTrue(result == Some(1946))
    },
  )
  end spec

end Day20Test

package aoc2018.day15

import zio.test.*

object Day15Test extends ZIOSpecDefault:

  private val fullSample = """#######
                             |#.G...#
                             |#...EG#
                             |#.#.#G#
                             |#..G#E#
                             |#.....#
                             |#######
                             |""".stripMargin

  private def outcome(input: String): Either[aoc2018.util.AocError, Int] = parse("sample", input)
    .map(part1)

  def spec: Spec[Any, Any] = suite("Day15")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects unknown cells"):
      assertTrue(
        Seq("####\n#GX#\n#.E#\n####\n", "####\n#GE#\n#@.#\n####\n")
          .forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - rejects a ragged map"):
      assertTrue(parse("sample", "####\n#.G#\n####\n").isLeft)
    ,
    test("parse - rejects a single-faction map"):
      assertTrue(parse("sample", "####\n#.E#\n####\n").isLeft)
    ,
    test("parse - captures walls and fighters in reading order"):
      val raw = """####
                  |#EG#
                  |####
                  |""".stripMargin
      val parsed = parse("sample", raw)
      assertTrue(
        parsed.map(_.walls) == Right(Set(
          Pos(0, 0),
          Pos(0, 1),
          Pos(0, 2),
          Pos(0, 3),
          Pos(1, 0),
          Pos(1, 3),
          Pos(2, 0),
          Pos(2, 1),
          Pos(2, 2),
          Pos(2, 3),
        )) &&
          parsed.map(_.fighters.map(f => (f.id, f.faction, f.pos))) ==
          Right(Seq((0, Faction.Elf, Pos(1, 1)), (1, Faction.Goblin, Pos(1, 2))))
      )
    ,
    test("part1 - full sample"):
      assertTrue(outcome(fullSample) == Right(27730))
    ,
    test("part1 - example: 46 rounds, 859 hp, 39514"):
      assertTrue(outcome("""#######
                           |#E..EG#
                           |#.#G.E#
                           |#E.##E#
                           |#G..#.#
                           |#..E#.#
                           |#######
                           |""".stripMargin) == Right(39514))
    ,
    test("part1 - example: 37 rounds, 982 hp, 36334"):
      assertTrue(outcome("""#######
                           |#G..#E#
                           |#E#E.E#
                           |#G.##.#
                           |#...#E#
                           |#...E.#
                           |#######
                           |""".stripMargin) == Right(36334))
    ,
    test("part1 - example: 35 rounds, 793 hp, 27755"):
      assertTrue(outcome("""#######
                           |#E.G#.#
                           |#.#G..#
                           |#G.#.G#
                           |#G..#.#
                           |#...E.#
                           |#######
                           |""".stripMargin) == Right(27755))
    ,
    test("part1 - example: 54 rounds, 536 hp, 28944"):
      assertTrue(outcome("""#######
                           |#.E...#
                           |#.#..G#
                           |#.###.#
                           |#E#G#G#
                           |#...#G#
                           |#######
                           |""".stripMargin) == Right(28944))
    ,
    test("part1 - example: 20 rounds, 937 hp, 18740"):
      assertTrue(outcome("""#########
                           |#G......#
                           |#.E.#...#
                           |#..##..G#
                           |#...##..#
                           |#...#...#
                           |#.G...G.#
                           |#.....G.#
                           |#########
                           |""".stripMargin) == Right(18740))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day15.txt").map(cave => assertTrue(part1(cave) == 243390)),
  )
  end spec

end Day15Test

package aoc2017.day22

import zio.test.*

object Day22Test extends ZIOSpecDefault:

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects an unknown character"):
      assertTrue(parse("sample", "#.\nx.").isLeft)
    ,
    test("parse - rejects a ragged map"):
      assertTrue(parse("sample", "#..\n#").isLeft)
    ,
    test("part1 - example infects 5 of the first 7 bursts"):
      readFile("inputs/Day22Example.txt").map(graph =>
        assertTrue(
          simulate(CarrierState(graph.infectedPositions, Position(0, 0), Direction.Up), 7) == 5
        )
      )
    ,
    test("part1 - example reaches 5587 infections after 10000 bursts"):
      readFile("inputs/Day22Example.txt").map(graph => assertTrue(part1(graph) == 5587))
    ,
    test("part1 - real input"):
      readFile("inputs/Day22.txt").map(graph => assertTrue(part1(graph) == part1Answer))
    ,
    test("part2 - example infects 26 of the first 100 bursts"):
      readFile("inputs/Day22Example.txt")
        .map(graph => assertTrue(simulateEvolved(evolvedStart(graph), 100) == 26))
    ,
    test("part2 - example reaches 2511944 infections after 10000000 bursts"):
      readFile("inputs/Day22Example.txt").map(graph => assertTrue(part2(graph) == 2511944))
    ,
    test("part2 - real input"):
      readFile("inputs/Day22.txt").map(graph => assertTrue(part2(graph) == part2Answer)),
  )
  end spec

  private val part1Answer: Int = 5305

  private val part2Answer: Int = 2511424

end Day22Test

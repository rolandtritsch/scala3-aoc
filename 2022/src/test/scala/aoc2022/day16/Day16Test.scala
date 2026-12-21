package aoc2022.day16

import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val example = """Valve AA has flow rate=0; tunnels lead to valves DD, II, BB
                          |Valve BB has flow rate=13; tunnels lead to valves CC, AA
                          |Valve CC has flow rate=2; tunnels lead to valves DD, BB
                          |Valve DD has flow rate=20; tunnels lead to valves CC, AA, EE
                          |Valve EE has flow rate=3; tunnels lead to valves FF, DD
                          |Valve FF has flow rate=0; tunnels lead to valves EE, GG
                          |Valve GG has flow rate=0; tunnels lead to valves FF, HH
                          |Valve HH has flow rate=22; tunnel leads to valve GG
                          |Valve II has flow rate=0; tunnels lead to valves AA, JJ
                          |Valve JJ has flow rate=21; tunnel leads to valve II""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse reads the official example valves"):
      assertTrue(parsed(example).exists(_.valves.size == 10))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a malformed line")(assertTrue(parse("test", "Valve AA flows").isLeft)),
    test("parse rejects a lowercase valve name"):
      assertTrue(
        parse(
          "test",
          "Valve AA has flow rate=0; tunnel leads to valve aa\n" +
            "Valve aa has flow rate=1; tunnel leads to valve AA",
        ).isLeft
      )
    ,
    test("parse rejects a duplicate valve name"):
      assertTrue(
        parse(
          "test",
          "Valve AA has flow rate=0; tunnel leads to valve BB\n" +
            "Valve BB has flow rate=1; tunnel leads to valve AA\n" +
            "Valve BB has flow rate=2; tunnel leads to valve AA",
        ).isLeft
      )
    ,
    test("parse rejects a tunnel to an unknown valve"):
      assertTrue(parse("test", "Valve AA has flow rate=0; tunnel leads to valve ZZ").isLeft)
    ,
    test("parse rejects input without the start valve"):
      assertTrue(parse("test", "Valve BB has flow rate=1; tunnel leads to valve BB").isLeft)
    ,
    test("parse rejects an empty tunnel list"):
      assertTrue(parse("test", "Valve AA has flow rate=0; tunnels lead to valves ").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(1651))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(1707))
    ,
    test("real input: part1"):
      for input <- readFile("inputs/Day16.txt") yield assertTrue(part1(input) == 1986)
    ,
    test("real input: part2"):
      for input <- readFile("inputs/Day16.txt") yield assertTrue(part2(input) == 2464),
  )
  end spec

end Day16Test

package aoc2023.day20

import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val example1: String = """broadcaster -> a, b, c
                                   |%a -> b
                                   |%b -> c
                                   |%c -> inv
                                   |&inv -> a""".stripMargin

  private val example2: String = """broadcaster -> a
                                   |%a -> inv, con
                                   |&inv -> b
                                   |%b -> con
                                   |&con -> output""".stripMargin

  private val rxExample: String = """broadcaster -> a1, a2
                                    |%a1 -> c1
                                    |&c1 -> g
                                    |%a2 -> b2
                                    |%b2 -> c2
                                    |&c2 -> g
                                    |&g -> rx""".stripMargin

  private val singleInputRxExample: String = """broadcaster -> a
                                               |%a -> c
                                               |&c -> g
                                               |&g -> rx""".stripMargin

  private val silentGateInputExample: String = """broadcaster -> sink
                                                 |sink -> g
                                                 |&g -> rx""".stripMargin

  private def parsed(input: String): Option[Network] = parse("test", input).toOption

  private def module(network: Network, name: String): Option[Module] = network.modules.get(name)

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse reads the first official example"):
      assertTrue(parsed(example1).exists(network =>
        network.modules.size == 5 &&
          module(network, "broadcaster").map(_.kind) == Some(ModuleKind.Broadcaster) &&
          module(network, "broadcaster").map(_.destinations) == Some(Seq("a", "b", "c")) &&
          module(network, "a").map(_.kind) == Some(ModuleKind.FlipFlop) &&
          module(network, "inv").map(_.kind) == Some(ModuleKind.Conjunction) &&
          network.inputs.get("a") == Some(Set("broadcaster", "inv")) &&
          network.inputs.get("b") == Some(Set("broadcaster", "a")) &&
          network.inputs.get("c") == Some(Set("broadcaster", "b")) &&
          network.inputs.get("inv") == Some(Set("c"))
      ))
    ,
    test("parse reads the second official example"):
      assertTrue(parsed(example2).exists(network =>
        network.modules.size == 5 &&
          module(network, "a").map(_.destinations) == Some(Seq("inv", "con")) &&
          module(network, "inv").map(_.kind) == Some(ModuleKind.Conjunction) &&
          module(network, "con").map(_.kind) == Some(ModuleKind.Conjunction) &&
          !network.modules.contains("output") && network.inputs.get("con") == Some(Set("a", "b")) &&
          network.inputs.get("inv") == Some(Set("a")) && network.inputs.get("b") == Some(Set("inv"))
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example1\n").isRight)
    ,
    test("parse ignores blank lines"):
      assertTrue(parse("test", s"\n$example1\n\n").isRight)
    ,
    test("parse accepts a declared untyped module"):
      assertTrue(
        parsed("broadcaster -> sink\nsink -> target")
          .flatMap(network => module(network, "sink").map(_.kind)) == Some(ModuleKind.Untyped)
      )
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without an arrow"):
      assertTrue(parse("test", "broadcaster a").isLeft)
    ,
    test("parse rejects a line with two arrows"):
      assertTrue(parse("test", "broadcaster -> a -> b").isLeft)
    ,
    test("parse rejects duplicate modules"):
      assertTrue(parse("test", "broadcaster -> a\n%a -> b\n%a -> c").isLeft)
    ,
    test("parse rejects an empty destination list"):
      assertTrue(parse("test", "broadcaster ->").isLeft)
    ,
    test("parse rejects duplicate destinations"):
      assertTrue(parse("test", "broadcaster -> a, a").isLeft)
    ,
    test("parse rejects an invalid module name"):
      assertTrue(parse("test", "%a b -> c").isLeft)
    ,
    test("parse rejects a missing broadcaster"):
      assertTrue(parse("test", "%a -> b").isLeft)
    ,
    test("parse rejects a prefixed broadcaster"):
      assertTrue(parse("test", "%broadcaster -> a").isLeft)
    ,
    test("part1 matches the first official example"):
      assertTrue(parsed(example1).map(part1) == Some(32000000L))
    ,
    test("part1 matches the second official example"):
      assertTrue(parsed(example2).map(part1) == Some(11687500L))
    ,
    test("part2 matches the two-input rx example"):
      assertTrue(parsed(rxExample).flatMap(part2) == Some(4L))
    ,
    test("part2 matches the single-input rx example"):
      assertTrue(parsed(singleInputRxExample).flatMap(part2) == Some(2L))
    ,
    test("part2 returns None when no module feeds rx"):
      assertTrue(parsed(example1).flatMap(part2).isEmpty && parsed(example2).flatMap(part2).isEmpty)
    ,
    test("part2 returns None when a gate input never sends a high pulse"):
      assertTrue(parsed(silentGateInputExample).flatMap(part2).isEmpty)
    ,
    test("real input: part1"):
      for
        network <- readFile("inputs/Day20.txt")
        result = part1(network)
      yield assertTrue(result == 703315117L)
    ,
    test("real input: part2"):
      for
        network <- readFile("inputs/Day20.txt")
        result = part2(network)
      yield assertTrue(result == Some(230402300925361L)),
  )
  end spec

end Day20Test

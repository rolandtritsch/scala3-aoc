package aoc2022.day11

import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example = """Monkey 0:
                          |  Starting items: 79, 98
                          |  Operation: new = old * 19
                          |  Test: divisible by 23
                          |    If true: throw to monkey 2
                          |    If false: throw to monkey 3
                          |
                          |Monkey 1:
                          |  Starting items: 54, 65, 75, 74
                          |  Operation: new = old + 6
                          |  Test: divisible by 19
                          |    If true: throw to monkey 2
                          |    If false: throw to monkey 0
                          |
                          |Monkey 2:
                          |  Starting items: 79, 60, 97
                          |  Operation: new = old * old
                          |  Test: divisible by 13
                          |    If true: throw to monkey 1
                          |    If false: throw to monkey 3
                          |
                          |Monkey 3:
                          |  Starting items: 74
                          |  Operation: new = old + 3
                          |  Test: divisible by 17
                          |    If true: throw to monkey 0
                          |    If false: throw to monkey 1""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse reads the official example monkeys"):
      val result = parsed(example)
      assertTrue(result.exists(_.monkeys.size == 4)) && assertTrue(
        result.flatMap(_.monkeys.headOption).map(_.items) == Some(Seq(BigInt(79), BigInt(98)))
      )
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse reads an empty starting item list"):
      val input = example.replace("Starting items: 79, 98", "Starting items:")
      assertTrue(parsed(input).flatMap(_.monkeys.headOption).exists(_.items.isEmpty))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a section with wrong line count"):
      assertTrue(parse("test", example.replace("    If false: throw to monkey 1", "")).isLeft)
    ,
    test("parse rejects non-sequential monkey numbers"):
      assertTrue(parse("test", example.replace("Monkey 1:", "Monkey 4:")).isLeft)
    ,
    test("parse rejects an invalid item"):
      assertTrue(parse("test", example.replace("79, 98", "79, x")).isLeft)
    ,
    test("parse rejects an unsupported operation"):
      assertTrue(parse("test", example.replace("old * 19", "old - 19")).isLeft)
    ,
    test("parse rejects a zero divisor"):
      assertTrue(parse("test", example.replace("divisible by 23", "divisible by 0")).isLeft)
    ,
    test("parse rejects an out-of-range target"):
      assertTrue(parse("test", example.replace("throw to monkey 3", "throw to monkey 9")).isLeft)
    ,
    test("parse rejects fewer than two monkeys"):
      val single = example.split("\n\n").head
      assertTrue(parse("test", single).isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(BigInt(10605)))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(BigInt(2713310158L)))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day11.txt")
        result = part1(input)
      yield assertTrue(result == BigInt(61005))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day11.txt")
        result = part2(input)
      yield assertTrue(result == BigInt(20567144694L)),
  )
  end spec

end Day11Test

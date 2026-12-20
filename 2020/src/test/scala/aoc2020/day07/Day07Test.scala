package aoc2020.day07

import aoc2020.util.AocError
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "light red bags contain 1 bright white bag, 2 muted yellow bags.",
    "dark orange bags contain 3 bright white bags, 4 muted yellow bags.",
    "bright white bags contain 1 shiny gold bag.",
    "muted yellow bags contain 2 shiny gold bags, 9 faded blue bags.",
    "shiny gold bags contain 1 dark olive bag, 2 vibrant plum bags.",
    "dark olive bags contain 3 faded blue bags, 4 dotted black bags.",
    "vibrant plum bags contain 5 faded blue bags, 6 dotted black bags.",
    "faded blue bags contain no other bags.",
    "dotted black bags contain no other bags.",
  ).mkString("\n")

  def spec: Spec[Any, AocError] = suite("Day07")(
    test("parse reads colors and required contents") {
      val parsed = parse("test", example).flatMap(input => validate("test", input))
      val first = parsed.toOption.flatMap(_.rules.headOption).map { rule =>
        (
          bagColorValue(rule.color),
          rule.contents.map(item => (item.count, bagColorValue(item.bag))),
        )
      }
      val expected = Some(("light red", Seq((1, "bright white"), (2, "muted yellow"))))
      assertTrue(first == expected)
    },
    test("parse accepts an empty bag") {
      val parsed = parse("test", "faded blue bags contain no other bags.")
      assertTrue(parsed.toOption.exists(_.rules.forall(_.contents.isEmpty)))
    },
    test("parse ignores surrounding whitespace") {
      val parsed = parse("test", "  faded blue bags contain no other bags.  \n")
      assertTrue(parsed.toOption.exists(_.rules.length == 1))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "\n").isLeft)),
    test("parse rejects a missing contain marker") {
      assertTrue(parse("test", "faded blue contains no other bags.").isLeft)
    },
    test("parse rejects a missing trailing period") {
      assertTrue(parse("test", "faded blue bags contain no other bags").isLeft)
    },
    test("parse rejects a non-positive count") {
      assertTrue(parse("test", "a b bags contain 0 c d bags.").isLeft)
    },
    test("parse rejects a non-numeric count") {
      assertTrue(parse("test", "a b bags contain x c d bags.").isLeft)
    },
    test("parse rejects a malformed bag word") {
      assertTrue(parse("test", "a b bags contain 2 c d bag.").isLeft)
    },
    test("parse rejects a malformed color") {
      assertTrue(parse("test", "a b bags contain 1 c9 d bag.").isLeft)
    },
    test("parse rejects duplicate contents in one rule") {
      assertTrue(parse("test", "a b bags contain 1 c d bag, 2 c d bags.").isLeft)
    },
    test("parse rejects duplicate bag rules") {
      val parsed = parse("test", "a b bags contain no other bags.\na b bags contain no other bags.")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("validate rejects an undefined bag color") {
      val parsed = parse("test", "a b bags contain 1 c d bag.")
      assertTrue(parsed.exists(input => validate("test", input).isLeft))
    },
    test("part1 matches the official example") {
      val result = parse("test", example).flatMap(input => validate("test", input)).toOption
        .map(part1)
      assertTrue(result == Some(4))
    },
    test("part1 avoids double-counting a color reachable by two paths") {
      val rules = Seq(
        "shiny gold bags contain no other bags.",
        "a b bags contain 1 shiny gold bag.",
        "c d bags contain 1 a b bag.",
        "e f bags contain 1 a b bag, 1 c d bag.",
      ).mkString("\n")
      val result = parse("test", rules).flatMap(input => validate("test", input)).toOption
        .map(part1)
      assertTrue(result == Some(3))
    },
    test("part2 matches the official example") {
      val result = parse("test", example).flatMap(input => validate("test", input)).toOption
        .map(part2)
      assertTrue(result == Some(32L))
    },
    test("part2 matches the deeper-chain example") {
      val rules = Seq(
        "shiny gold bags contain 2 dark red bags.",
        "dark red bags contain 2 dark orange bags.",
        "dark orange bags contain 2 dark yellow bags.",
        "dark yellow bags contain 2 dark green bags.",
        "dark green bags contain 2 dark blue bags.",
        "dark blue bags contain 2 dark violet bags.",
        "dark violet bags contain no other bags.",
      ).mkString("\n")
      val result = parse("test", rules).flatMap(input => validate("test", input)).toOption
        .map(part2)
      assertTrue(result == Some(126L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day07.txt")
        result = part1(input)
      yield assertTrue(result == 278)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day07.txt")
        result = part2(input)
      yield assertTrue(result == 45157L)
    },
  )
  end spec

end Day07Test

package aoc2023.day04

import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val example: String = """Card 1: 41 48 83 86 17 | 83 86  6 31 17  9 48 53
Card 2: 13 32 20 16 61 | 61 30 68 82 17 32 24 19
Card 3:  1 21 53 59 44 | 69 82 63 72 16 21 14  1
Card 4: 41 92 73 84 69 | 59 84 76 51 58  5 54 83
Card 5: 87 83 26 28 32 | 88 30 70 12 93 22 82 36
Card 6: 31 18 13 56 72 | 74 77 10 23 35 67 36 11"""

  private def parsed(input: String): Option[Seq[Card]] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(cards =>
        cards.map(card => (card.id, matchingCount(card))) ==
          Seq(1 -> 4, 2 -> 2, 3 -> 2, 4 -> 1, 5 -> 0, 6 -> 0)
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse reads an example card's numbers"):
      assertTrue(
        parsed(example).map(_.head) ==
          Some(Card(1, Seq(41, 48, 83, 86, 17), Seq(83, 86, 6, 31, 17, 9, 48, 53)))
      )
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without a colon"):
      assertTrue(parse("test", "Card 1 41 48 | 83 86").isLeft)
    ,
    test("parse rejects a line without a bar"):
      assertTrue(parse("test", "Card 1: 41 48 83").isLeft)
    ,
    test("parse rejects an extra bar"):
      assertTrue(parse("test", "Card 1: 41 | 83 | 86").isLeft)
    ,
    test("parse rejects a non-sequential card number"):
      assertTrue(parse("test", "Card 2: 41 | 83").isLeft)
    ,
    test("parse rejects a malformed header"):
      assertTrue(parse("test", "Ticker 1: 41 | 83").isLeft)
    ,
    test("parse rejects an invalid card number"):
      assertTrue(parse("test", "Card x: 41 | 83").isLeft)
    ,
    test("parse rejects no winning numbers"):
      assertTrue(parse("test", "Card 1: | 83").isLeft)
    ,
    test("parse rejects no owned numbers"):
      assertTrue(parse("test", "Card 1: 41 |").isLeft)
    ,
    test("parse rejects a non-numeric token"):
      assertTrue(parse("test", "Card 1: 41 | 83 x").isLeft)
    ,
    test("parse rejects a negative number"):
      assertTrue(parse("test", "Card 1: 41 | -83").isLeft)
    ,
    test("points matches the official example"):
      assertTrue(parsed(example).exists(_.map(points) == Seq(8L, 2L, 2L, 1L, 0L, 0L)))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(13L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(30L))
    ,
    test("part2 keeps a card with no matching numbers un-copied"):
      assertTrue(part2(Seq(Card(1, Seq(1), Seq(2)))) == 1L)
    ,
    test("part2 propagates copies won by duplicated cards"):
      assertTrue(
        part2(
          Seq(Card(1, Seq(1, 2), Seq(1, 2)), Card(2, Seq(1), Seq(1)), Card(3, Seq(1), Seq(2)))
        ) == 7L
      )
    ,
    test("part2 stops copying at the last card"):
      assertTrue(part2(Seq(Card(1, Seq(1, 2, 3), Seq(1, 2, 3)), Card(2, Seq(1), Seq(2)))) == 3L)
    ,
    test("real input: part1"):
      for
        cards <- readFile("inputs/Day04.txt")
        result = part1(cards)
      yield assertTrue(result == 23678L)
    ,
    test("real input: part2"):
      for
        cards <- readFile("inputs/Day04.txt")
        result = part2(cards)
      yield assertTrue(result == 15455663L),
  )
  end spec

end Day04Test

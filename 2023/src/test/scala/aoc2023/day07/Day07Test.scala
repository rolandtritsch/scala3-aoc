package aoc2023.day07

import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val example: String = """32T3K 765
                                  |T55J5 684
                                  |KK677 28
                                  |KTJJT 220
                                  |QQQJA 483""".stripMargin

  private def parsed(input: String): Option[Seq[HandBid]] = parse("test", input).toOption

  private def handOf(raw: String): Option[Hand] = parse("test", s"$raw 1").toOption
    .flatMap(_.headOption.map(_.hand))

  private def typeOf(raw: String): Option[HandType] = handOf(raw).map(handType)

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists { entries =>
        entries.length == 5 && entries.headOption.exists { entry =>
          handCards(entry.hand) == Seq(Card.Three, Card.Two, Card.Ten, Card.Three, Card.King) &&
          entry.bid == 765L
        }
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts extra spacing and tabs between hand and bid"):
      assertTrue(parse("test", "32T3K    765\nT55J5\t684").isRight)
    ,
    test("parse ignores blank lines between hands"):
      assertTrue(parsed("32T3K 765\n\nQQQJA 483\n").map(_.length) == Some(2))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects whitespace-only input")(assertTrue(parse("test", "  \n\n").isLeft)),
    test("parse rejects a hand with fewer than five cards"):
      assertTrue(parse("test", "AAAA 1").isLeft)
    ,
    test("parse rejects a hand with more than five cards"):
      assertTrue(parse("test", "AAAAAA 1").isLeft)
    ,
    test("parse rejects an invalid card character"):
      assertTrue(parse("test", "AAA1A 1").isLeft)
    ,
    test("parse rejects a line missing the bid")(assertTrue(parse("test", "AAAAA").isLeft)),
    test("parse rejects an extra token")(assertTrue(parse("test", "AAAAA 1 extra").isLeft)),
    test("parse rejects a non-numeric bid")(assertTrue(parse("test", "AAAAA abc").isLeft)),
    test("parse rejects a negative bid")(assertTrue(parse("test", "AAAAA -5").isLeft)),
    test("handType classifies every category"):
      assertTrue(
        Seq[(String, HandType)](
          "AAAAA" -> HandType.FiveOfAKind,
          "AA8AA" -> HandType.FourOfAKind,
          "23332" -> HandType.FullHouse,
          "TTT98" -> HandType.ThreeOfAKind,
          "23432" -> HandType.TwoPair,
          "A23A4" -> HandType.OnePair,
          "23456" -> HandType.HighCard,
        ).forall((raw, expected) => typeOf(raw).contains(expected))
      )
    ,
    test("compareHands breaks type ties by card strength"):
      val fourOfAKind =
        for
          left <- handOf("33332")
          right <- handOf("2AAAA")
        yield compareHands(left, right) > 0
      val fullHouse =
        for
          left <- handOf("77888")
          right <- handOf("77788")
        yield compareHands(left, right) > 0
      assertTrue(fourOfAKind.contains(true) && fullHouse.contains(true))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(6440L))
    ,
    test("real input: part1"):
      for
        handBids <- readFile("inputs/Day07.txt")
        result = part1(handBids)
      yield assertTrue(result == 246795406L),
  )
  end spec

end Day07Test

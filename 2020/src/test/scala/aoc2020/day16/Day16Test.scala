package aoc2020.day16

import aoc2020.util.AocError
import zio.test.*

object Day16Test extends ZIOSpecDefault:

  private val example: String = Seq(
    "class: 1-3 or 5-7",
    "row: 6-11 or 33-44",
    "seat: 13-40 or 45-50",
    "",
    "your ticket:",
    "7,1,14",
    "",
    "nearby tickets:",
    "7,3,47",
    "40,4,50",
    "55,2,20",
    "38,6,12",
  ).mkString("\n")

  private val exampleInput: Input = Input(
    fields = Seq(
      TicketField("class", Seq(InclusiveRange(1, 3), InclusiveRange(5, 7))),
      TicketField("row", Seq(InclusiveRange(6, 11), InclusiveRange(33, 44))),
      TicketField("seat", Seq(InclusiveRange(13, 40), InclusiveRange(45, 50))),
    ),
    yourTicket = Ticket(Seq(7, 1, 14)),
    nearbyTickets = Seq(
      Ticket(Seq(7, 3, 47)),
      Ticket(Seq(40, 4, 50)),
      Ticket(Seq(55, 2, 20)),
      Ticket(Seq(38, 6, 12)),
    ),
  )

  private val afterRules: String = example.dropWhile(_ != '\n').drop(1)

  private val part2Fields: Seq[TicketField] = Seq(
    TicketField("departure class", Seq(InclusiveRange(0, 1), InclusiveRange(4, 19))),
    TicketField("row", Seq(InclusiveRange(0, 5), InclusiveRange(8, 19))),
    TicketField("seat", Seq(InclusiveRange(0, 13), InclusiveRange(16, 19))),
  )

  private val part2Tickets: Seq[Ticket] =
    Seq(Ticket(Seq(3, 9, 18)), Ticket(Seq(15, 1, 5)), Ticket(Seq(5, 14, 9)))

  // The rules fix position 0 = row, then position 1 = departure class, so only 12 is a departure.
  private val part2ExampleInput: Input = Input(part2Fields, Ticket(Seq(11, 12, 13)), part2Tickets)

  def spec: Spec[Any, AocError] = suite("Day16")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates surrounding whitespace") {
      val spaced =
        Seq("  class: 1-3  or  5-7  ", "", " your ticket: ", " 7 ", "", " nearby tickets: ", " 5 ")
          .mkString("\n")
      val expected = Input(
        fields = Seq(TicketField("class", Seq(InclusiveRange(1, 3), InclusiveRange(5, 7)))),
        yourTicket = Ticket(Seq(7)),
        nearbyTickets = Seq(Ticket(Seq(5))),
      )
      assertTrue(parse("test", spaced) == Right(expected))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing section")(assertTrue(parse("test", "class: 1-3 or 5-7").isLeft)),
    test("parse rejects a field rule without a colon") {
      assertTrue(parse("test", "class 1-3\n\n" + afterRules).isLeft)
    },
    test("parse rejects an empty field name") {
      assertTrue(parse("test", " : 1-3\n\n" + afterRules).isLeft)
    },
    test("parse rejects a malformed range") {
      assertTrue(
        parse("test", "class: 1-3 or x\n\n" + afterRules).isLeft,
        parse("test", "class: 1-3 or 5\n\n" + afterRules).isLeft,
      )
    },
    test("parse rejects a reversed range") {
      assertTrue(parse("test", "class: 5-3\n\n" + afterRules).isLeft)
    },
    test("parse rejects duplicate field names") {
      val duplicated = Seq(
        "class: 1-3 or 5-7",
        "class: 6-11 or 33-44",
        "",
        "your ticket:",
        "7,1",
        "",
        "nearby tickets:",
        "7,3",
      ).mkString("\n")
      assertTrue(parse("test", duplicated).isLeft)
    },
    test("parse rejects a missing your-ticket header") {
      val bad = Seq("class: 1-3 or 5-7", "", "ticket:", "7", "", "nearby tickets:", "7")
        .mkString("\n")
      assertTrue(parse("test", bad).isLeft)
    },
    test("parse rejects a missing nearby-tickets header") {
      val bad = Seq("class: 1-3 or 5-7", "", "your ticket:", "7", "", "others:", "7").mkString("\n")
      assertTrue(parse("test", bad).isLeft)
    },
    test("parse rejects a non-numeric ticket value") {
      val bad = Seq("class: 1-3 or 5-7", "", "your ticket:", "7,x", "", "nearby tickets:", "7,2")
        .mkString("\n")
      assertTrue(parse("test", bad).isLeft)
    },
    test("parse rejects ticket widths that differ from the field count") {
      val badYourTicket =
        Seq("class: 1-3 or 5-7", "", "your ticket:", "7", "", "nearby tickets:", "7,2")
          .mkString("\n")
      val badNearby =
        Seq("class: 1-3 or 5-7", "", "your ticket:", "7,2", "", "nearby tickets:", "7,2,4")
          .mkString("\n")
      assertTrue(parse("test", badYourTicket).isLeft, parse("test", badNearby).isLeft)
    },
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 71)),
    test("part2 matches the official part-two example rules") {
      assertTrue(part2(part2ExampleInput) == Some(12L))
    },
    test("part2 discards nearby tickets with values no field accepts") {
      val withInvalid = part2ExampleInput
        .copy(nearbyTickets = part2ExampleInput.nearbyTickets :+ Ticket(Seq(3, 9, 20)))
      assertTrue(part2(withInvalid) == Some(12L))
    },
    test("part2 returns none when the field order stays ambiguous") {
      val ambiguous = Input(
        fields = Seq(
          TicketField("departure a", Seq(InclusiveRange(0, 19))),
          TicketField("b", Seq(InclusiveRange(0, 19))),
        ),
        yourTicket = Ticket(Seq(1, 2)),
        nearbyTickets = Seq(Ticket(Seq(3, 4))),
      )
      assertTrue(part2(ambiguous) == None)
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day16.txt")
        result = part1(input)
      yield assertTrue(result == 21071)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day16.txt")
        result = part2(input)
      yield assertTrue(result == Some(3429967441937L))
    },
  )
  end spec

end Day16Test

package aoc2020.day13

import aoc2020.util.AocError
import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example: String = "939\n7,13,x,x,59,x,31,19"

  private val exampleInput: Input = Input(
    939L,
    Seq(
      ScheduledBus(BusId(7), 0),
      ScheduledBus(BusId(13), 1),
      ScheduledBus(BusId(59), 4),
      ScheduledBus(BusId(31), 6),
      ScheduledBus(BusId(19), 7),
    ),
  )

  def spec: Spec[Any, AocError] = suite("Day13")(
    test("parse reads the official example") {
      assertTrue(parse("test", example) == Right(exampleInput))
    },
    test("parse tolerates whitespace around entries") {
      assertTrue(
        parse("test", " 939 \n 7 , 13 , x ") ==
          Right(Input(939L, Seq(ScheduledBus(BusId(7), 0), ScheduledBus(BusId(13), 1))))
      )
    },
    test("parse rejects the wrong number of lines") {
      assertTrue(
        parse("test", "").isLeft,
        parse("test", "939").isLeft,
        parse("test", "939\n7\n13").isLeft,
      )
    },
    test("parse rejects an invalid timestamp") {
      assertTrue(
        parse("test", "-1\n7").isLeft,
        parse("test", "abc\n7").isLeft,
        parse("test", "\n7").isLeft,
      )
    },
    test("parse rejects invalid bus entries") {
      assertTrue(
        parse("test", "939\n7,,13").isLeft,
        parse("test", "939\n7,0").isLeft,
        parse("test", "939\n7,-2").isLeft,
        parse("test", "939\n7,13a").isLeft,
        parse("test", "939\n7,13,").isLeft,
      )
    },
    test("parse rejects a bus list with no buses in service") {
      assertTrue(parse("test", "939\nx,x").isLeft)
    },
    test("part1 matches the official example")(assertTrue(part1(exampleInput) == 295L)),
    test("part2 matches the official example")(assertTrue(part2(exampleInput) == Some(1068781L))),
    test("part2 matches the additional official examples") {
      val examples = Seq(
        ("17,x,13,19", 3417L),
        ("67,7,59,61", 754018L),
        ("67,x,7,59,61", 779210L),
        ("67,7,x,59,61", 1261476L),
        ("1789,37,47,1889", 1202161486L),
      )
      assertTrue(examples.forall { case (schedule, expected) =>
        parse("test", s"0\n$schedule").map(part2) == Right(Some(expected))
      })
    },
    test("part2 rejects an inconsistent schedule") {
      assertTrue(parse("test", "0\n2,2").map(part2) == Right(None))
    },
    test("real input: part1 and part2") {
      for
        input <- readFile("inputs/Day13.txt")
        result1 = part1(input)
        result2 = part2(input)
      yield assertTrue(result1 == 2305L, result2 == Some(552612234243498L))
    },
  )
  end spec

end Day13Test

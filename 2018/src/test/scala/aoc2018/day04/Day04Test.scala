package aoc2018.day04

import aoc2018.util.AocError
import zio.test.*

object Day04Test extends ZIOSpecDefault:

  private val part1Answer = 131469
  private val part2Answer = 96951

  private val example: String = """[1518-11-01 00:00] Guard #10 begins shift
                                  |[1518-11-01 00:05] falls asleep
                                  |[1518-11-01 00:25] wakes up
                                  |[1518-11-01 00:30] falls asleep
                                  |[1518-11-01 00:55] wakes up
                                  |[1518-11-01 23:58] Guard #99 begins shift
                                  |[1518-11-02 00:40] falls asleep
                                  |[1518-11-02 00:50] wakes up
                                  |[1518-11-03 00:05] Guard #10 begins shift
                                  |[1518-11-03 00:24] falls asleep
                                  |[1518-11-03 00:29] wakes up
                                  |[1518-11-04 00:02] Guard #99 begins shift
                                  |[1518-11-04 00:36] falls asleep
                                  |[1518-11-04 00:46] wakes up
                                  |[1518-11-05 00:03] Guard #99 begins shift
                                  |[1518-11-05 00:45] falls asleep
                                  |[1518-11-05 00:55] wakes up""".stripMargin

  def spec: Spec[Any, Any] = suite("Day04")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects malformed timestamps and events"):
      assertTrue(
        Seq(
          "[1518-11-01 00:00] napping",
          "[1518-11-01 00:00] falls asleep extra",
          "[x518-11-01 00:00] wakes up",
          "1518-11-01 00:00] wakes up",
          "[1518-11-01 00:00 falls asleep",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - maps a begin-shift record to its guard id"):
      assertTrue(
        parse("sample", "[1518-11-01 23:58] Guard #99 begins shift").map(_.records) ==
          Right(Seq(Record(DateTime(1518, 11, 1, 23, 58), Event.BeginShift(99))))
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day04-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day04-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official sample"):
      assertTrue(parse("sample", example).map(part1) == Right(240))
    ,
    test("part1 - reorders out-of-order records before solving"):
      assertTrue(
        parse("sample", example.linesIterator.toSeq.reverse.mkString("\n")).map(part1) == Right(240)
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day04.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - official sample"):
      assertTrue(parse("sample", example).map(part2) == Right(4455))
    ,
    test("part2 - real input"):
      readFile("inputs/Day04.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day04Test

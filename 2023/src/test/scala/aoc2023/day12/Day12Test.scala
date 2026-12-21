package aoc2023.day12

import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val example: String = """???.### 1,1,3
                                  |.??..??...?##. 1,1,3
                                  |?#?#?#?#?#?#?#? 1,3,1,6
                                  |????.#...#... 4,1,1
                                  |????.######..#####. 1,6,5
                                  |?###???????? 3,2,1""".stripMargin

  private def parsed(input: String): Option[Seq[ConditionRecord]] = parse("test", input).toOption

  private def recordOf(line: String): Option[ConditionRecord] = parsed(line).flatMap(_.headOption)

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists { records =>
        records.length == 6 && records.headOption.exists { record =>
          record.springs == Seq(
            SpringState.Unknown,
            SpringState.Unknown,
            SpringState.Unknown,
            SpringState.Operational,
            SpringState.Damaged,
            SpringState.Damaged,
            SpringState.Damaged,
          ) && record.damagedGroups == Seq(1, 1, 3)
        } && records.lastOption.exists(_.damagedGroups == Seq(3, 2, 1))
      })
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse accepts extra spacing and tabs between pattern and groups"):
      assertTrue(parse("test", "???.###    1,1,3\n?###????????\t3,2,1").isRight)
    ,
    test("parse ignores blank lines between records"):
      assertTrue(parsed("???.### 1,1,3\n\n?###???????? 3,2,1\n").map(_.length) == Some(2))
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects whitespace-only input")(assertTrue(parse("test", "  \n\n").isLeft)),
    test("parse rejects an invalid spring character"):
      assertTrue(parse("test", "???.###X 1,1,3").isLeft)
    ,
    test("parse rejects a line missing the groups")(assertTrue(parse("test", "???.###").isLeft)),
    test("parse rejects an extra token")(assertTrue(parse("test", "???.### 1,1,3 extra").isLeft)),
    test("parse rejects a non-numeric group")(assertTrue(parse("test", "???.### a,3").isLeft)),
    test("parse rejects a zero group")(assertTrue(parse("test", "???.### 0,3").isLeft)),
    test("parse rejects an empty group entry")(assertTrue(parse("test", "???.### 1,,3").isLeft)),
    test("countArrangements matches every official example row"):
      assertTrue(
        Seq(
          "???.### 1,1,3" -> 1L,
          ".??..??...?##. 1,1,3" -> 4L,
          "?#?#?#?#?#?#?#? 1,3,1,6" -> 1L,
          "????.#...#... 4,1,1" -> 1L,
          "????.######..#####. 1,6,5" -> 4L,
          "?###???????? 3,2,1" -> 10L,
        ).forall { case (line, expected) =>
          recordOf(line).map(countArrangements).contains(expected)
        }
      )
    ,
    test("countArrangements is zero for an unsatisfiable record"):
      assertTrue(recordOf("###... 2").map(countArrangements).contains(0L))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(21L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(525152L))
    ,
    test("real input: part1"):
      for
        records <- readFile("inputs/Day12.txt")
        result = part1(records)
      yield assertTrue(result == 7402L)
    ,
    test("real input: part2"):
      for
        records <- readFile("inputs/Day12.txt")
        result = part2(records)
      yield assertTrue(result == 3384337640277L),
  )
  end spec

end Day12Test

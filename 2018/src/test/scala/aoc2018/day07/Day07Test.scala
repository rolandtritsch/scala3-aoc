package aoc2018.day07

import aoc2018.util.AocError
import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val part1Answer = "JDEKPFABTUHOQSXVYMLZCNIGRW"

  private val example = """Step C must be finished before step A can begin.
                          |Step C must be finished before step F can begin.
                          |Step A must be finished before step B can begin.
                          |Step A must be finished before step D can begin.
                          |Step B must be finished before step E can begin.
                          |Step D must be finished before step E can begin.
                          |Step F must be finished before step E can begin.
                          |""".stripMargin

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse - rejects malformed dependencies"):
      assertTrue(
        Seq(
          "not a dependency",
          "Step 1 must be finished before step A can begin.",
          "step C must be finished before step A can begin.",
          "Step C must be finished before step a can begin.",
          "Step C must be finished before step A can begin",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("parse - rejects an empty dependency list"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - maps steps to dependencies"):
      assertTrue(
        parse("sample", "Step C must be finished before step A can begin.\n")
          .map(_.map(dep => (stepName(dep.before), stepName(dep.after)))) == Right(Seq(('C', 'A')))
      )
    ,
    test("part1 - example"):
      assertTrue(parse("sample", example).map(part1) == Right("CABDFE"))
    ,
    test("readFile - real input"):
      readFile("inputs/Day07.txt").map(deps => assertTrue(part1(deps) == part1Answer))
    ,
    test("readFile - rejects malformed line with location"):
      readFile("inputs/Day07Invalid.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.ParseError("inputs/Day07Invalid.txt", message) => message.contains("line 2")
          case _                                                       => false
        })
      ),
  )
  end spec

end Day07Test

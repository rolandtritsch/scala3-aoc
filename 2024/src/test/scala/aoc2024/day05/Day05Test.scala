package aoc2024.day05

import aoc2024.util.AocError
import zio.test.*

object Day05Test extends ZIOSpecDefault:

  private val example = """47|53
                          |97|13
                          |97|61
                          |97|47
                          |75|29
                          |61|13
                          |75|53
                          |29|13
                          |97|29
                          |53|29
                          |61|53
                          |97|53
                          |61|29
                          |47|13
                          |75|47
                          |97|75
                          |47|61
                          |75|61
                          |47|29
                          |75|13
                          |53|13
                          |
                          |75,47,61,53,29
                          |97,61,53,29,13
                          |75,29,13
                          |75,97,47,61,53
                          |61,13,29
                          |97,13,75,29,47""".stripMargin

  /** Project the opaque page numbers so assertions can compare plain integers. */
  private def rulePairs(rules: Seq[OrderRule]): Seq[(Int, Int)] = rules
    .map(rule => (pageValue(rule.earlier), pageValue(rule.later)))

  /** Project each update's page numbers so assertions can compare plain integers. */
  private def updatePages(updates: Seq[Update]): Seq[Seq[Int]] = updates
    .map(update => update.pages.map(pageValue))

  def spec: Spec[Any, Any] = suite("Day05")(
    test("parse - official example"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(queue => rulePairs(queue.rules)) == Right(Seq(
          (47, 53),
          (97, 13),
          (97, 61),
          (97, 47),
          (75, 29),
          (61, 13),
          (75, 53),
          (29, 13),
          (97, 29),
          (53, 29),
          (61, 53),
          (97, 53),
          (61, 29),
          (47, 13),
          (75, 47),
          (97, 75),
          (47, 61),
          (75, 61),
          (47, 29),
          (75, 13),
          (53, 13),
        )),
        parsed.map(queue => updatePages(queue.updates)) == Right(Seq(
          Seq(75, 47, 61, 53, 29),
          Seq(97, 61, 53, 29, 13),
          Seq(75, 29, 13),
          Seq(75, 97, 47, 61, 53),
          Seq(61, 13, 29),
          Seq(97, 13, 75, 29, 47),
        )),
      )
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected ordering rules and updates"))
      )
    ,
    test("parse - missing blank line between sections"):
      assertTrue(
        parse("sample", "47|53\n75,47,61,53,29") == Left(
          AocError.ParseError("sample", "expected a blank line between the rules and the updates")
        )
      )
    ,
    test("parse - empty rules section"):
      assertTrue(
        parse("sample", "\n47,53,29") ==
          Left(AocError.ParseError("sample", "line 1: expected at least one ordering rule"))
      )
    ,
    test("parse - missing updates section"):
      assertTrue(
        parse("sample", "47|53\n\n") ==
          Left(AocError.ParseError("sample", "line 3: expected at least one update"))
      )
    ,
    test("parse - rule with wrong field count"):
      assertTrue(
        parse("sample", "47|53|79\n\n1,2,3") == Left(
          AocError.ParseError("sample", "line 1: expected two pages separated by '|', found 3")
        )
      )
    ,
    test("parse - invalid page number in a rule"):
      assertTrue(
        parse("sample", "47|abc\n\n1,2,3") ==
          Left(AocError.ParseError("sample", "line 1: invalid page number 'abc'"))
      )
    ,
    test("parse - negative page number"):
      assertTrue(
        parse("sample", "-1|53\n\n1,2,3") ==
          Left(AocError.ParseError("sample", "line 1: invalid page number '-1'"))
      )
    ,
    test("parse - invalid page number in an update"):
      assertTrue(
        parse("sample", "47|53\n\n47,x,29") ==
          Left(AocError.ParseError("sample", "line 3: invalid page number 'x'"))
      )
    ,
    test("parse - even number of pages in an update"):
      assertTrue(
        parse("sample", "47|53\n\n47,53") ==
          Left(AocError.ParseError("sample", "line 3: expected an odd number of pages, found 2"))
      )
    ,
    test("parse - duplicate pages in an update"):
      assertTrue(
        parse("sample", "47|53\n\n47,53,47") ==
          Left(AocError.ParseError("sample", "line 3: duplicate page numbers"))
      )
    ,
    test("parse - blank line inside the updates"):
      assertTrue(
        parse("sample", "47|53\n\n47,53,29\n\n1,2,3") ==
          Left(AocError.ParseError("sample", "line 4: invalid page number ''"))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(143))
    ,
    test("part1 - rules about absent pages do not apply"):
      assertTrue(parse("sample", "1|9\n\n5,6,7").map(part1) == Right(6))
    ,
    test("part1 - skips incorrectly ordered updates"):
      assertTrue(parse("sample", "47|53\n\n47,53,1\n53,47,1").map(part1) == Right(53))
    ,
    test("part1 - single page update"):
      assertTrue(parse("sample", "1|2\n\n7").map(part1) == Right(7))
    ,
    test("readFile - real input"):
      readFile("inputs/Day05.txt").map(queue =>
        assertTrue(
          queue.rules.length == 1176,
          queue.updates.length == 201,
          queue.updates.forall(update => update.pages.length % 2 == 1),
        )
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day05-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day05-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day05.txt").map(queue => assertTrue(part1(queue) == 6949))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(123))
    ,
    test("part2 - already ordered updates contribute nothing"):
      assertTrue(parse("sample", "47|53\n\n47,53,1").map(part2) == Right(0))
    ,
    test("part2 - reorders a single rule"):
      assertTrue(parse("sample", "2|1\n\n1,2,3").map(part2) == Right(1))
    ,
    test("part2 - real input"):
      readFile("inputs/Day05.txt").map(queue => assertTrue(part2(queue) == 4145)),
  )
  end spec

end Day05Test

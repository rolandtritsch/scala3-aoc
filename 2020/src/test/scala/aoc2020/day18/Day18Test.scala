package aoc2020.day18

import aoc2020.util.AocError
import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val example: String = """1 + 2 * 3 + 4 * 5 + 6
                                  |1 + (2 * 3) + (4 * (5 + 6))
                                  |2 * 3 + (4 * 5)
                                  |5 + (8 * 3 + 9 + 3 * 4 * 3)
                                  |5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))
                                  |((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2""".stripMargin

  private def evaluated(line: String): Option[Long] = parse("test", line).toOption.map(part1)

  private def evaluatedPart2(line: String): Option[Long] = parse("test", line).toOption.map(part2)

  def spec: Spec[Any, AocError] = suite("Day18")(
    test("parse reads every official example line") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => input.expressions.length == 6))
    },
    test("parse builds a flat operator chain") {
      val parsed = parse("test", "1 + 2 * 3")
      val expected = Input(Seq(Expression.Operation(
        Expression.Number(1),
        Seq(Operator.Add -> Expression.Number(2), Operator.Multiply -> Expression.Number(3)),
      )))
      assertTrue(parsed == Right(expected))
    },
    test("parse nests parenthesised groups as operands") {
      val parsed = parse("test", "2 * (3 + 4)")
      val expected = Input(Seq(Expression.Operation(
        Expression.Number(2),
        Seq(
          Operator.Multiply ->
            Expression.Operation(Expression.Number(3), Seq(Operator.Add -> Expression.Number(4)))
        ),
      )))
      assertTrue(parsed == Right(expected))
    },
    test("parse ignores surrounding whitespace and blank lines") {
      val parsed = parse("test", "\n  1+2  \n\n 3 * 4 \n")
      assertTrue(parsed.toOption.exists(input => input.expressions.length == 2))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects an unknown character")(assertTrue(parse("test", "1 + x").isLeft)),
    test("parse rejects a missing closing parenthesis")(assertTrue(
      parse("test", "1 + (2 * 3").isLeft
    )),
    test("parse rejects an unmatched closing parenthesis")(assertTrue(
      parse("test", "1 + 2)").isLeft
    )),
    test("parse rejects a trailing operator")(assertTrue(parse("test", "1 + ").isLeft)),
    test("parse rejects juxtaposed operands")(assertTrue(parse("test", "1 2").isLeft)),
    test("parse rejects an empty parenthesis group")(assertTrue(parse("test", "()").isLeft)),
    test("part1 matches every official example expression") {
      val results = Seq(
        "1 + 2 * 3 + 4 * 5 + 6" -> 71L,
        "1 + (2 * 3) + (4 * (5 + 6))" -> 51L,
        "2 * 3 + (4 * 5)" -> 26L,
        "5 + (8 * 3 + 9 + 3 * 4 * 3)" -> 437L,
        "5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))" -> 12240L,
        "((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2" -> 13632L,
      )
      assertTrue(results.forall { case (line, value) => evaluated(line) == Some(value) })
    },
    test("part1 matches the official example sum") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part1(input) == 26457L))
    },
    test("part2 matches every official example expression") {
      val results = Seq(
        "1 + 2 * 3 + 4 * 5 + 6" -> 231L,
        "1 + (2 * 3) + (4 * (5 + 6))" -> 51L,
        "2 * 3 + (4 * 5)" -> 46L,
        "5 + (8 * 3 + 9 + 3 * 4 * 3)" -> 1445L,
        "5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))" -> 669060L,
        "((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2" -> 23340L,
      )
      assertTrue(results.forall { case (line, value) => evaluatedPart2(line) == Some(value) })
    },
    test("part2 matches the official example sum") {
      val parsed = parse("test", example)
      assertTrue(parsed.toOption.exists(input => part2(input) == 694173L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day18.txt")
        result = part1(input)
      yield assertTrue(result == 209335026987L)
    },
    test("real input: part2") {
      for
        input <- readFile("inputs/Day18.txt")
        result = part2(input)
      yield assertTrue(result == 33331817392479L)
    },
  )
  end spec

end Day18Test

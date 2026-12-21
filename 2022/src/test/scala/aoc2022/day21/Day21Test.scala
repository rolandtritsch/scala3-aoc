package aoc2022.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example = """root: pppw + sjmn
                          |dbpl: 5
                          |cczh: sllz + lgvd
                          |zczc: 2
                          |ptdq: humn - dvpt
                          |dvpt: 3
                          |lfqf: 4
                          |humn: 5
                          |ljgn: 2
                          |sjmn: drzm * dbpl
                          |sllz: 4
                          |pppw: cczh / lfqf
                          |lgvd: ljgn * ptdq
                          |drzm: hmdt - zczc
                          |hmdt: 32""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day21")(
    test("parse reads the official example monkeys"):
      assertTrue(parsed(example).exists(_.monkeys.size == 15))
    ,
    test("parse accepts surrounding whitespace and a trailing newline"):
      assertTrue(parse("test", s" $example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", s"$example\n\n").isLeft)),
    test("parse rejects a line without a colon")(assertTrue(parse("test", "root 5").isLeft)),
    test("parse rejects an invalid monkey name")(assertTrue(parse("test", "Root: 5").isLeft)),
    test("parse rejects an invalid number")(assertTrue(parse("test", "root: abc").isLeft)),
    test("parse rejects an unknown operator"):
      assertTrue(parse("test", "root: a ^ b\na: 1\nb: 2").isLeft)
    ,
    test("parse rejects a malformed job"):
      assertTrue(parse("test", "root: a + b + c\na: 1\nb: 2\nc: 3").isLeft)
    ,
    test("parse rejects a duplicate monkey name"):
      assertTrue(parse("test", "root: 1\nroot: 2").isLeft)
    ,
    test("parse rejects a reference to an unknown monkey"):
      assertTrue(parse("test", "root: a + b\na: 1").isLeft)
    ,
    test("parse rejects a dependency cycle"):
      assertTrue(parse("test", "root: a + b\na: b + a\nb: a + b").isLeft)
    ,
    test("parse rejects input without a root monkey"):
      assertTrue(parse("test", "a: 1").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(Right(BigInt(152))))
    ,
    test("part1 multiplies using arbitrary-precision integers"):
      val input = "root: a * b\na: 99999999999999999999\nb: 99999999999999999999"
      assertTrue(
        parsed(input).map(part1) ==
          Some(Right(BigInt("99999999999999999999") * BigInt("99999999999999999999")))
      )
    ,
    test("part1 fails on division by zero"):
      val input = "root: a / b\na: 1\nb: 0"
      assertTrue(parsed(input).map(part1).exists(_.isLeft))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(Right(BigInt(301))))
    ,
    test("part2 ignores the number given for humn"):
      val input = example.replace("humn: 5", "humn: 12345")
      assertTrue(parsed(input).map(part2) == Some(Right(BigInt(301))))
    ,
    test("part2 solves an addition below root"):
      val input = "root: a + b\na: humn + c\nc: 4\nb: 10\nhumn: 0"
      assertTrue(parsed(input).map(part2) == Some(Right(BigInt(6))))
    ,
    test("part2 solves a subtraction with humn on the right"):
      val input = "root: a + b\na: c - humn\nc: 10\nb: 4\nhumn: 1"
      assertTrue(parsed(input).map(part2) == Some(Right(BigInt(6))))
    ,
    test("part2 solves a multiplication below root"):
      val input = "root: a * b\na: 3\nb: humn + c\nc: 1\nhumn: 0"
      assertTrue(parsed(input).map(part2) == Some(Right(BigInt(2))))
    ,
    test("part2 solves a division with humn as the divisor"):
      val input = "root: a + b\na: c / humn\nc: 10\nb: 2\nhumn: 1"
      assertTrue(parsed(input).map(part2) == Some(Right(BigInt(5))))
    ,
    test("part2 rejects input without humn"):
      assertTrue(parse("test", "root: a + b\na: 1\nb: 2").flatMap(part2).isLeft)
    ,
    test("part2 rejects input where humn does not reach root"):
      assertTrue(parse("test", "root: a + b\na: 1\nb: 2\nhumn: 7").flatMap(part2).isLeft)
    ,
    test("part2 rejects input where root yells a number"):
      assertTrue(parse("test", "root: 5\nhumn: 7").flatMap(part2).isLeft)
    ,
    test("part2 rejects a division that does not divide evenly"):
      val input = "root: a + b\na: humn * c\nc: 3\nb: 10\nhumn: 1"
      assertTrue(parse("test", input).flatMap(part2).isLeft)
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day21.txt")
        result = part1(input)
      yield assertTrue(result == Right(BigInt(72664227897438L)))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day21.txt")
        result = part2(input)
      yield assertTrue(result == Right(BigInt(3916491093817L))),
  )
  end spec

end Day21Test

package aoc2024.day19

import aoc2024.util.AocError
import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val example = """r, wr, b, g, bwu, rb, gb, br
                          |
                          |brwrr
                          |bggr
                          |gbbr
                          |rrbgbr
                          |ubwu
                          |bwurrg
                          |brgr
                          |bbrgwb""".stripMargin

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse - example onsen"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.towels.length) == Right(8),
        parsed.map(_.designs.length) == Right(8),
        parsed.map(_.towels.headOption.map(_.pattern)) == Right(Some(Seq(Stripe.Red))),
        parsed.map(_.designs.headOption.map(_.stripes)) ==
          Right(Some(Seq(Stripe.Black, Stripe.Red, Stripe.White, Stripe.Red, Stripe.Red))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(6))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected a towel pattern line"))
      )
    ,
    test("parse - missing separator"):
      assertTrue(
        parse("sample", "r, wr\nbrwrr") ==
          Left(AocError.ParseError("sample", "line 2: expected a blank line"))
      )
    ,
    test("parse - empty towel pattern"):
      assertTrue(
        parse("sample", "r, , wr\n\nbrwrr") ==
          Left(AocError.ParseError("sample", "line 1: empty towel pattern at column 3"))
      )
    ,
    test("parse - invalid towel stripe"):
      assertTrue(
        parse("sample", "r, x\n\nbrwrr") ==
          Left(AocError.ParseError("sample", "line 1: invalid stripe 'x' at column 4"))
      )
    ,
    test("parse - empty design"):
      assertTrue(
        parse("sample", "r\n\nbrwrr\n\nb") ==
          Left(AocError.ParseError("sample", "line 4: empty design"))
      )
    ,
    test("parse - invalid design stripe"):
      assertTrue(
        parse("sample", "r, wr\n\nbrwrx") ==
          Left(AocError.ParseError("sample", "line 3: invalid stripe 'x' at column 5"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day19.txt")
        .map(onsen => assertTrue(onsen.towels.length == 447, onsen.designs.length == 400))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day19-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day19-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(6))
    ,
    test("part1 - single towel covers design"):
      assertTrue(parse("sample", "rrr\n\nrrr").map(part1) == Right(1))
    ,
    test("part1 - mix of possible and impossible designs"):
      assertTrue(parse("sample", "r, b\n\nrrrb\nrrrw").map(part1) == Right(1))
    ,
    test("part1 - real input"):
      readFile("inputs/Day19.txt").map(onsen => assertTrue(part1(onsen) == 278))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(BigInt(16)))
    ,
    test("part2 - multiple arrangements of one design"):
      assertTrue(parse("sample", "r, rr, rrr\n\nrrrrr").map(part2) == Right(BigInt(13)))
    ,
    test("part2 - impossible designs contribute zero"):
      assertTrue(parse("sample", "r, b\n\nrrrb\nrrrw").map(part2) == Right(BigInt(1)))
    ,
    test("part2 - real input"):
      readFile("inputs/Day19.txt")
        .map(onsen => assertTrue(part2(onsen) == BigInt(569808947758890L))),
  )
  end spec

end Day19Test

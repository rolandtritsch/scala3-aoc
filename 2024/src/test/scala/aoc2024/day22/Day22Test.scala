package aoc2024.day22

import aoc2024.util.AocError
import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val example = """1
                          |10
                          |100
                          |2024""".stripMargin

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse - example"):
      val parsed = parse("sample", example)
      assertTrue(parsed.map(_.map(secretValue)) == Right(Seq(1L, 10L, 100L, 2024L)))
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(_.size) == Right(4))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one secret number"))
      )
    ,
    test("parse - empty line"):
      assertTrue(
        parse("sample", "1\n\n2") == Left(AocError.ParseError("sample", "line 2: empty line"))
      )
    ,
    test("parse - whitespace"):
      assertTrue(
        parse("sample", "1 ") ==
          Left(AocError.ParseError("sample", "line 1: unexpected whitespace at column 2"))
      )
    ,
    test("parse - non-numeric"):
      assertTrue(
        parse("sample", "abc") ==
          Left(AocError.ParseError("sample", "line 1: expected a non-negative integer"))
      )
    ,
    test("parse - out of range"):
      assertTrue(
        parse("sample", "16777216") == Left(
          AocError.ParseError("sample", "line 1: secret number must be in [0, 16777216): 16777216")
        )
      )
    ,
    test("nextSecret - first ten secrets after 123"):
      assertTrue(
        parse("sample", "123").map(_.head)
          .map(secret => (1 to 10).map(step => secretValue(advance(secret, step)))) == Right(Seq(
          15887950L, 16495136L, 527345L, 704524L, 1553684L, 12683156L, 11100544L, 12249484L,
          7753432L, 5908254L,
        ))
      )
    ,
    test("advance - zero steps returns the initial secret"):
      assertTrue(
        parse("sample", "123").map(_.head).map(secret => secretValue(advance(secret, 0))) ==
          Right(123L)
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(37327623L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day22.txt").map(secrets => assertTrue(part1(secrets) == 18525593556L))
    ,
    test("readFile - real input"):
      readFile("inputs/Day22.txt").map(secrets => assertTrue(secrets.size == 2244))
    ,
    test("prices - first ten prices after 123"):
      assertTrue(
        parse("sample", "123").map(_.head).map(secret => prices(secret).take(10)) ==
          Right(Seq(3, 0, 6, 5, 4, 4, 6, 4, 4, 2))
      )
    ,
    test("priceChanges - changes of the first ten prices after 123"):
      assertTrue(
        parse("sample", "123").map(_.head).map(secret => priceChanges(prices(secret).take(10))) ==
          Right(Seq(-3, 6, -1, -1, 0, 2, -2, 0, -2))
      )
    ,
    test("sequenceCode - every four-change sequence encodes to a unique in-range code"):
      val codes =
        for
          a <- -9 to 9
          b <- -9 to 9
          c <- -9 to 9
          d <- -9 to 9
        yield sequenceCode(Seq(a, b, c, d))
      assertTrue(
        codes.size == 130321,
        codes.distinct.size == codes.size,
        codes.min == 0,
        codes.max == 130320,
      )
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", "1\n2\n3\n2024").map(part2) == Right(23L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day22.txt").map(secrets => assertTrue(part2(secrets) == 2089L))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day22-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day22-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day22Test

package aoc2026.day08

import aoc2026.util.AocError
import zio.*
import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example = """Seed: abcde
                          |Password start: 60
                          |Password length: 8""".stripMargin

  private val examplePuzzle = Puzzle(seed("abcde"), passwordStart(60), passwordLength(8))

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse - official example"):
      assertTrue(parse("sample", example) == Right(examplePuzzle))
    ,
    test("parse - blank lines and spacing are ignored"):
      assertTrue(
        parse("sample", "  Seed :  ab \n\n Password start: 60 \nPassword length: 8\n") ==
          Right(Puzzle(seed("ab"), passwordStart(60), passwordLength(8)))
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", " \n") == Left(AocError.ParseError("sample", "missing 'Seed' field"))
      )
    ,
    test("parse - missing password length"):
      assertTrue(
        parse("sample", "Seed: ab\nPassword start: 3") ==
          Left(AocError.ParseError("sample", "missing 'Password length' field"))
      )
    ,
    test("parse - missing password start"):
      assertTrue(
        parse("sample", "Seed: ab\nPassword length: 3") ==
          Left(AocError.ParseError("sample", "missing 'Password start' field"))
      )
    ,
    test("parse - unknown field"):
      assertTrue(
        parse("sample", "Seed: ab\nBanana: 3") ==
          Left(AocError.ParseError("sample", "line 2: unknown field 'Banana'"))
      )
    ,
    test("parse - missing colon"):
      assertTrue(
        parse("sample", "Seed ab") ==
          Left(AocError.ParseError("sample", "line 1: expected 'Label: value', got 'Seed ab'"))
      )
    ,
    test("parse - invalid seed"):
      assertTrue(
        parse("sample", "Seed: a1") ==
          Left(AocError.ParseError("sample", "line 1: invalid seed 'a1'"))
      )
    ,
    test("parse - empty seed"):
      assertTrue(
        parse("sample", "Seed: ") == Left(AocError.ParseError("sample", "line 1: invalid seed ''"))
      )
    ,
    test("parse - uppercase seed is rejected"):
      assertTrue(
        parse("sample", "Seed: AB") ==
          Left(AocError.ParseError("sample", "line 1: invalid seed 'AB'"))
      )
    ,
    test("parse - non-positive start"):
      assertTrue(
        parse("sample", "Password start: 0") ==
          Left(AocError.ParseError("sample", "line 1: expected a positive integer, got '0'"))
      )
    ,
    test("parse - non-numeric length"):
      assertTrue(
        parse("sample", "Password length: x") ==
          Left(AocError.ParseError("sample", "line 1: expected a positive integer, got 'x'"))
      )
    ,
    test("parse - duplicate field"):
      assertTrue(
        parse("sample", "Seed: ab\nSeed: cd") ==
          Left(AocError.ParseError("sample", "line 2: duplicate 'Seed' field"))
      )
    ,
    test("parse - line number counts blank lines"):
      assertTrue(
        parse("sample", "Seed: ab\n\nBanana: 3") ==
          Left(AocError.ParseError("sample", "line 3: unknown field 'Banana'"))
      )
    ,
    test("extend - steps from the official example"):
      val steps = Seq(
        1 -> "abcdea",
        2 -> "abcdeacb",
        3 -> "abcdeacbedc",
        4 -> "abcdeacbedccaed",
        5 -> "abcdeacbedccaedebcae",
        11 -> "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc",
      )
      assertTrue(steps.forall { (step, expected) =>
        val length = 5 + step * (step + 1) / 2
        extend(seed("abcde"), length) == Right(expected)
      })
    ,
    test("extend - shorter than the seed returns the seed"):
      assertTrue(extend(seed("abcde"), 3) == Right("abcde"))
    ,
    test("extend - seed too short for the next step"):
      assertTrue(
        extend(seed("a"), 3) ==
          Left(AocError.ValidationError("seed is too short to copy 2 letters at step 2"))
      )
    ,
    test("part1 - official example"):
      assertTrue(part1(examplePuzzle) == Right("dceacbed"))
    ,
    test("part2 - official example"):
      assertTrue(part2(examplePuzzle) == Right("edebcaac"))
    ,
    test("readFile - real input"):
      readFile("inputs/Day08.txt").map(puzzle =>
        assertTrue(puzzle == Puzzle(seed("qkftmdcw"), passwordStart(1485), passwordLength(16)))
      )
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day08-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day08-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - real input"):
      readFile("inputs/Day08.txt")
        .map(puzzle => assertTrue(part1(puzzle) == Right("kmtfcdmtqtqwcdmk")))
    ,
    test("part2 - real input"):
      readFile("inputs/Day08.txt")
        .map(puzzle => assertTrue(part2(puzzle) == Right("cftmkfqwmdcmkfqw"))),
  )
  end spec

end Day08Test

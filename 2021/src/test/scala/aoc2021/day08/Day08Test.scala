package aoc2021.day08

import zio.test.*

object Day08Test extends ZIOSpecDefault:

  private val example =
    """be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd edb | fdgacbe cefdb cefbgd gcbe
      |edbfga begcd cbg gc gcadebf fbgde acbgfd abcde gfcbed gfec | fcgedb cgb dgebacf gc
      |fgaebd cg bdaec gdafb agbcfd gdcbef bgcad gfac gcb cdgabef | cg cg fdcagb cbg
      |fbegcd cbd adcefb dageb afcb bc aefdc ecdab fgdeca fcdbega | efabcd cedba gadfec cb
      |aecbfdg fbg gf bafeg dbefa fcge gcbea fcaegb dgceab fcbdga | gecf egdcabf bgf bfgea
      |fgeab ca afcebg bdacfeg cfaedg gcfdb baec bfadeg bafgc acf | gebdcfa ecba ca fadegcb
      |dbcfg fgd bdegcaf fgec aegbdf ecdfab fbedc dacgb gdcebf gf | cefg dcbef fcge gbcadfe
      |bdfegc cbegaf gecbf dfcage bdacg ed bedf ced adcbefg gebcd | ed bcgafe cdgba cbgef
      |egadfb cdbfeg cegd fecab cgb gbdefca cg fgcdab egfdb bfceg | gbdfcae bgc cg cgb
      |gcafb gcf dcaebfg ecagb gf abcdeg gaef cafbge fdbac fegbdc | fgae cfgab fg bagce"""
      .stripMargin

  def spec: Spec[Any, Any] = suite("Day08")(
    test("parse reads the official example entries"):
      val entries = parse("test", example).toOption.map(_.entries)
      val shape = entries.map(_.map(e => (e.patterns.length, e.output.length)))
      assertTrue(shape == Some(Seq.fill(10)((10, 4))))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a missing pipe"):
      assertTrue(parse("test", "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd edb").isLeft)
    ,
    test("parse rejects an invalid signal letter"):
      assertTrue(
        parse(
          "test",
          "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd edz | fdgacbe cefdb cefbgd gcbe",
        ).isLeft
      )
    ,
    test("parse rejects a repeated signal letter"):
      assertTrue(
        parse(
          "test",
          "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd eeb | fdgacbe cefdb cefbgd gcbe",
        ).isLeft
      )
    ,
    test("parse rejects fewer than ten signal patterns"):
      assertTrue(
        parse(
          "test",
          "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd | fdgacbe cefdb cefbgd gcbe",
        ).isLeft
      )
    ,
    test("parse rejects duplicate signal patterns"):
      assertTrue(
        parse(
          "test",
          "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd be | fdgacbe cefdb cefbgd gcbe",
        ).isLeft
      )
    ,
    test("parse rejects more than four output digits"):
      assertTrue(
        parse(
          "test",
          "be cfbegad cbdgef fgaecd cgeb fdcge agebfd fecdb fabcd edb | fdgacbe cefdb cefbgd gcbe gc",
        ).isLeft
      )
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).toOption.exists(input => part1(input) == 26))
    ,
    test("part2 decodes the single official example"):
      val single =
        "acedgfb cdfbe gcdfa fbcad dab cefabd cdfgeb eafb cagedb ab | cdfeb fcadb cdfeb cdbaf"
      val result = parse("test", single).toOption.flatMap(input => part2(input).toOption)
      assertTrue(result == Some(5353))
    ,
    test("part2 matches the official example"):
      val result = parse("test", example).toOption.flatMap(input => part2(input).toOption)
      assertTrue(result == Some(61229))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day08.txt")
        result = part1(input)
      yield assertTrue(result == 514)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day08.txt")
        result = part2(input)
      yield assertTrue(result == Right(1012272)),
  )
  end spec

end Day08Test

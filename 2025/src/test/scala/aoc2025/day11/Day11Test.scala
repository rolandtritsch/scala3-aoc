package aoc2025.day11

import aoc2025.util.AocError
import zio.*
import zio.test.*

object Day11Test extends ZIOSpecDefault:

  private val example = """aaa: you hhh
                          |you: bbb ccc
                          |bbb: ddd eee
                          |ccc: ddd eee fff
                          |ddd: ggg
                          |eee: out
                          |fff: out
                          |ggg: out
                          |hhh: ccc fff iii
                          |iii: out""".stripMargin

  private val filterExample = """svr: aaa bbb
                                |aaa: fft
                                |fft: ccc
                                |bbb: tty
                                |tty: ccc
                                |ccc: ddd eee
                                |ddd: hub
                                |hub: fff
                                |eee: dac
                                |dac: fff
                                |fff: ggg hhh
                                |ggg: out
                                |hhh: out""".stripMargin

  private val tinyWiring = Wiring(Map(Device("you") -> Seq(Device("out"))))

  def spec: Spec[Any, Any] = suite("Day11")(
    test("parse - tiny wiring"):
      assertTrue(parse("sample", "you: out") == Right(tinyWiring))
    ,
    test("parse - official example"):
      assertTrue(parse("sample", example).map(_.links.size) == Right(10))
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "  \n") ==
          Left(AocError.ParseError("sample", "expected at least one device"))
      )
    ,
    test("parse - missing colon"):
      assertTrue(
        parse("sample", "you out") ==
          Left(AocError.ParseError("sample", "line 1: expected 'device: outputs', got 'you out'"))
      )
    ,
    test("parse - missing device name"):
      assertTrue(
        parse("sample", ": out") ==
          Left(AocError.ParseError("sample", "line 1: missing device name"))
      )
    ,
    test("parse - device name with whitespace"):
      assertTrue(
        parse("sample", "two words: out") ==
          Left(AocError.ParseError("sample", "line 1: invalid device name 'two words'"))
      )
    ,
    test("parse - duplicate device"):
      assertTrue(
        parse("sample", "aaa: out\naaa: out") ==
          Left(AocError.ParseError("sample", "line 2: duplicate device 'aaa'"))
      )
    ,
    test("parse - no outputs"):
      assertTrue(
        parse("sample", "aaa:") ==
          Left(AocError.ParseError("sample", "line 1: device 'aaa' has no outputs"))
      )
    ,
    test("parse - invalid output"):
      assertTrue(
        parse("sample", "aaa: b: c") ==
          Left(AocError.ParseError("sample", "line 1: invalid output 'b:'"))
      )
    ,
    test("parse - cycle"):
      assertTrue(
        parse("sample", "aaa: bbb\nbbb: aaa") ==
          Left(AocError.ParseError("sample", "wiring contains a cycle through 'aaa'"))
      )
    ,
    test("parse - undefined output is a sink"):
      assertTrue(
        parse("sample", "you: out").map(_.links.getOrElse(Device("out"), Seq.empty)) ==
          Right(Seq.empty)
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day11.txt").map(wiring => assertTrue(wiring.links.size == 581))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day11-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day11-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - tiny wiring"):
      assertTrue(parse("sample", "you: out").map(part1) == Right(1L))
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(5L))
    ,
    test("part1 - real input"):
      readFile("inputs/Day11.txt").map(wiring => assertTrue(part1(wiring) == 543L))
    ,
    test("part2 - tiny wiring"):
      assertTrue(parse("sample", "you: out").map(part2) == Right(0L))
    ,
    test("part2 - single path through both filter devices"):
      assertTrue(parse("sample", "svr: dac\ndac: fft\nfft: out").map(part2) == Right(1L))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", filterExample).map(part2) == Right(2L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day11.txt").map(wiring => assertTrue(part2(wiring) == 479511112939968L)),
  )
  end spec

end Day11Test

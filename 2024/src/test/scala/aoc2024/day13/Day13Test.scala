package aoc2024.day13

import aoc2024.util.AocError
import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example = """Button A: X+94, Y+34
                          |Button B: X+22, Y+67
                          |Prize: X=8400, Y=5400
                          |
                          |Button A: X+26, Y+66
                          |Button B: X+67, Y+21
                          |Prize: X=12748, Y=12176
                          |
                          |Button A: X+17, Y+86
                          |Button B: X+84, Y+37
                          |Prize: X=7870, Y=6450
                          |
                          |Button A: X+69, Y+23
                          |Button B: X+27, Y+71
                          |Prize: X=18641, Y=10279""".stripMargin

  private val firstExampleMachine =
    ClawMachine(Button(94, 34), Button(22, 67), Position(8400, 5400))

  def spec: Spec[Any, Any] = suite("Day13")(
    test("parse - example machines"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.values.length) == Right(4),
        parsed.map(_.values.headOption) == Right(Some(firstExampleMachine)),
        parsed.map(_.values.lastOption.map(_.prize)) == Right(Some(Position(18641, 10279))),
      )
    ,
    test("parse - extra blank lines separate the same machines"):
      assertTrue(parse("sample", example.replace("\n\n", "\n\n\n")) == parse("sample", example))
    ,
    test("parse - surrounding whitespace is ignored"):
      assertTrue(parse("sample", s"  $example \n").map(_.values.length) == Right(4))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", " \n ") ==
          Left(AocError.ParseError("sample", "expected at least one machine"))
      )
    ,
    test("parse - incomplete machine block"):
      assertTrue(
        parse("sample", "Button A: X+1, Y+2\nButton B: X+3, Y+4") ==
          Left(AocError.ParseError("sample", "line 2: machine 1: expected 3 lines, found 2"))
      )
    ,
    test("parse - buttons in the wrong order"):
      assertTrue(
        parse("sample", "Button B: X+1, Y+2\nButton A: X+3, Y+4\nPrize: X=4, Y=6") ==
          Left(AocError.ParseError(
            "sample",
            "line 1: expected 'Button A: X+<dx>, Y+<dy>', found 'Button B: X+1, Y+2'",
          ))
      )
    ,
    test("parse - missing blank line between machines"):
      assertTrue(
        parse(
          "sample",
          "Button A: X+1, Y+2\nButton B: X+3, Y+4\nPrize: X=4, Y=6\n" +
            "Button A: X+1, Y+2\nButton B: X+3, Y+4\nPrize: X=4, Y=6",
        ) == Left(AocError.ParseError("sample", "line 6: machine 1: expected 3 lines, found 6"))
      )
    ,
    test("parse - malformed prize line"):
      assertTrue(
        parse("sample", "Button A: X+1, Y+2\nButton B: X+3, Y+4\nPrize: X=4") == Left(
          AocError
            .ParseError("sample", "line 3: expected 'Prize: X=<x>, Y=<y>', found 'Prize: X=4'")
        )
      )
    ,
    test("parse - coordinate out of range"):
      assertTrue(
        parse(
          "sample",
          "Button A: X+99999999999999999999, Y+2\nButton B: X+3, Y+4\nPrize: X=4, Y=6",
        ) == Left(
          AocError.ParseError("sample", "line 1: X coordinate out of range: 99999999999999999999")
        )
      )
    ,
    test("tokenCost - three tokens per A press and one per B press"):
      assertTrue(tokenCost(Presses(80, 40)) == 280)
    ,
    test("winningPresses - independent buttons need the exact counts"):
      val machine = firstExampleMachine
      assertTrue(
        winningPresses(machine, machine.prize, Some(100)).contains(Presses(80, 40)),
        winningPresses(machine, machine.prize, Some(100)).map(tokenCost).contains(280),
      )
    ,
    test("winningPresses - independent buttons reject a prize with fractional counts"):
      val machine = ClawMachine(Button(26, 66), Button(67, 21), Position(12748, 12176))
      assertTrue(winningPresses(machine, machine.prize, Some(100)).isEmpty)
    ,
    test("winningPresses - the press limit rejects counts above it"):
      val machine = firstExampleMachine
      assertTrue(winningPresses(machine, machine.prize, Some(79)).isEmpty)
    ,
    test("winningPresses - a prize at the origin needs no presses"):
      val machine = ClawMachine(Button(1, 2), Button(3, 4), Position(0, 0))
      assertTrue(winningPresses(machine, machine.prize, Some(100)).contains(Presses(0, 0)))
    ,
    test("winningPresses - parallel buttons spend more on the cheaper B button"):
      val machine = ClawMachine(Button(1, 0), Button(2, 0), Position(4, 0))
      assertTrue(
        winningPresses(machine, machine.prize, None).contains(Presses(0, 2)),
        winningPresses(machine, machine.prize, None).map(tokenCost).contains(2),
      )
    ,
    test("winningPresses - parallel buttons spend more on A when B needs too many presses"):
      val machine = ClawMachine(Button(10, 0), Button(1, 0), Position(12, 0))
      assertTrue(
        winningPresses(machine, machine.prize, None).contains(Presses(1, 2)),
        winningPresses(machine, machine.prize, None).map(tokenCost).contains(5),
      )
    ,
    test("winningPresses - parallel buttons respect the press limit"):
      val machine = ClawMachine(Button(1, 0), Button(2, 0), Position(4, 0))
      assertTrue(winningPresses(machine, machine.prize, Some(1)).isEmpty)
    ,
    test("winningPresses - parallel buttons reject a prize off their line"):
      val machine = ClawMachine(Button(1, 2), Button(2, 4), Position(0, 1))
      assertTrue(winningPresses(machine, machine.prize, None).isEmpty)
    ,
    test("winningPresses - parallel buttons solve a machine that only moves along Y"):
      val machine = ClawMachine(Button(0, 4), Button(0, 6), Position(0, 12))
      assertTrue(winningPresses(machine, machine.prize, None).contains(Presses(0, 2)))
    ,
    test("winningPresses - a still A button is never pressed"):
      val machine = ClawMachine(Button(0, 0), Button(2, 3), Position(6, 9))
      assertTrue(winningPresses(machine, machine.prize, None).contains(Presses(0, 3)))
    ,
    test("winningPresses - two still buttons reach only the origin"):
      val machine = ClawMachine(Button(0, 0), Button(0, 0), Position(0, 0))
      assertTrue(
        winningPresses(machine, Position(0, 0), None).contains(Presses(0, 0)),
        winningPresses(machine, Position(1, 0), None).isEmpty,
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(480))
    ,
    test("readFile - real input"):
      readFile("inputs/Day13.txt").map(machines => assertTrue(machines.values.length == 320))
    ,
    test("part1 - real input"):
      readFile("inputs/Day13.txt").map(machines => assertTrue(part1(machines) == 34393))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right(875318608908L))
    ,
    test("part2 - real input"):
      readFile("inputs/Day13.txt").map(machines => assertTrue(part2(machines) == 83551068361379L)),
  )
  end spec

end Day13Test

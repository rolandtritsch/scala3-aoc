package aoc2024.day17

import aoc2024.util.AocError
import zio.test.*

object Day17Test extends ZIOSpecDefault:

  private val officialExample = """Register A: 729
                                  |Register B: 0
                                  |Register C: 0
                                  |
                                  |Program: 0,1,5,4,3,0""".stripMargin

  def spec: Spec[Any, Any] = suite("Day17")(
    test("parse - official example"):
      val parsed = parse("sample", officialExample)
      assertTrue(
        parsed.map(_.registers) == Right(Registers(729L, 0L, 0L)),
        parsed.map(_.program.instructions.size) == Right(3),
      )
    ,
    test("parse - empty input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError(
          "sample",
          "expected 5 lines (three registers, a blank line, and the program), got 0",
        ))
      )
    ,
    test("parse - missing blank line"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |Program: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(AocError.ParseError(
          "sample",
          "expected 5 lines (three registers, a blank line, and the program), got 4",
        ))
      )
    ,
    test("parse - line four is not blank"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |oops
                    |Program: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(
          AocError
            .ParseError("sample", "line 4: expected a blank line between registers and program")
        )
      )
    ,
    test("parse - malformed register line"):
      val input = """Register D: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(
          AocError.ParseError("sample", "line 1: expected 'Register A: <non-negative integer>'")
        )
      )
    ,
    test("parse - negative register value"):
      val input = """Register A: -1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(
          AocError
            .ParseError("sample", "line 1: Register A value must be a non-negative integer: -1")
        )
      )
    ,
    test("parse - whitespace in register value"):
      val input = """Register A: 1 2
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) ==
          Left(AocError.ParseError("sample", "line 1: unexpected whitespace at column 14"))
      )
    ,
    test("parse - missing program prefix"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Code: 0,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(
          AocError
            .ParseError("sample", "line 5: expected 'Program: <comma-separated 3-bit numbers>'")
        )
      )
    ,
    test("parse - empty program"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: """.stripMargin
      assertTrue(
        parse("sample", input) == Left(AocError.ParseError("sample", "line 5: empty program"))
      )
    ,
    test("parse - empty program value"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,,1""".stripMargin
      assertTrue(
        parse("sample", input) ==
          Left(AocError.ParseError("sample", "line 5: empty program value at position 2"))
      )
    ,
    test("parse - whitespace in program"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0, 1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(
          AocError
            .ParseError("sample", "line 5: program value ' 1' is not a 3-bit number at position 2")
        )
      )
    ,
    test("parse - program value out of range"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,8""".stripMargin
      assertTrue(
        parse("sample", input) ==
          Left(AocError.ParseError("sample", "line 5: program value out of range [0, 7]: 8"))
      )
    ,
    test("parse - odd number of program values"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,1,2""".stripMargin
      assertTrue(
        parse("sample", input) ==
          Left(AocError.ParseError("sample", "line 5: program has an odd number of values (3)"))
      )
    ,
    test("parse - reserved combo operand 7"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 5,7""".stripMargin
      assertTrue(
        parse("sample", input) ==
          Left(AocError.ParseError("sample", "line 5: instruction 0: combo operand 7 is reserved"))
      )
    ,
    test("parse - jump target must be an instruction boundary"):
      val input = """Register A: 1
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 3,1""".stripMargin
      assertTrue(
        parse("sample", input) == Left(AocError.ParseError(
          "sample",
          "line 5: instruction 0: jump target 1 is not an instruction boundary",
        ))
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", officialExample).map(part1) == Right("4,6,3,5,6,3,5,2,1,0"))
    ,
    test("part1 - out of literal and register operands"):
      val input = """Register A: 10
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 5,0,5,1,5,4""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("0,1,2"))
    ,
    test("part1 - official register-A 2024 example"):
      val input = """Register A: 2024
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,1,5,4,3,0""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("4,2,5,6,7,7,7,7,3,1,0"))
    ,
    test("part1 - bxl literal"):
      val input = """Register A: 0
                    |Register B: 29
                    |Register C: 0
                    |
                    |Program: 1,7,5,5""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("2"))
    ,
    test("part1 - bxc ignores operand"):
      val input = """Register A: 0
                    |Register B: 2024
                    |Register C: 43690
                    |
                    |Program: 4,0,5,5""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("2"))
    ,
    test("part1 - bst combo register"):
      val input = """Register A: 0
                    |Register B: 0
                    |Register C: 9
                    |
                    |Program: 2,6,5,5""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("1"))
    ,
    test("part1 - bdv copies division into B"):
      val input = """Register A: 10
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 6,1,5,5""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("5"))
    ,
    test("part1 - cdv copies division into C"):
      val input = """Register A: 10
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 7,1,5,6""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("5"))
    ,
    test("part1 - jnz does not jump when A is zero"):
      val input = """Register A: 0
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 3,4,5,0""".stripMargin
      assertTrue(parse("sample", input).map(part1) == Right("0"))
    ,
    test("part1 - real input"):
      readFile("inputs/Day17.txt").map(machine =>
        assertTrue(
          machine.registers == Registers(46337277L, 0L, 0L),
          machine.program.instructions.size == 8,
          part1(machine) == "7,4,2,0,5,0,5,3,7",
        )
      )
    ,
    test("part2 - official example"):
      val input = """Register A: 2024
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 0,3,5,4,3,0""".stripMargin
      val parsed = parse("sample", input)
      val reproduces = parsed.exists { machine =>
        val candidate = machine.copy(registers = machine.registers.copy(a = 117440L))
        part1(candidate) == "0,3,5,4,3,0"
      }
      assertTrue(parsed.map(part2) == Right(Some(117440L)), reproduces)
    ,
    test("part2 - program with no reproducing register A value"):
      val input = """Register A: 9
                    |Register B: 0
                    |Register C: 0
                    |
                    |Program: 5,1""".stripMargin
      assertTrue(
        parse("sample", input).map(part1) == Right("1"),
        parse("sample", input).map(part2) == Right(None),
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day17.txt").map { machine =>
        val candidate = part2(machine)
        val reproduces = candidate.exists { registerA =>
          part1(machine.copy(registers = machine.registers.copy(a = registerA))) ==
            machine.program.values.mkString(",")
        }
        assertTrue(
          candidate == Some(202991746427434L),
          reproduces,
          machine.program.values.mkString(",") == "2,4,1,1,7,5,4,4,1,4,0,3,5,5,3,0",
        )
      }
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day17-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day17-missing.txt", _) => true
          case _                                                     => false
        })
      ),
  )
  end spec

end Day17Test

package aoc2018.day19

import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val example = """#ip 0
                          |seti 5 0 1
                          |seti 6 0 2
                          |addi 0 1 0
                          |addr 1 2 3
                          |setr 1 0 0
                          |seti 8 0 4
                          |seti 9 0 5""".stripMargin

  private val exampleProgram = Program(
    ipBinding = 0,
    instructions = Vector(
      Instruction(Opcode.Seti, 5, 0, 1),
      Instruction(Opcode.Seti, 6, 0, 2),
      Instruction(Opcode.Addi, 0, 1, 0),
      Instruction(Opcode.Addr, 1, 2, 3),
      Instruction(Opcode.Setr, 1, 0, 0),
      Instruction(Opcode.Seti, 8, 0, 4),
      Instruction(Opcode.Seti, 9, 0, 5),
    ),
  )

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse - official example"):
      assertTrue(parse("example", example) == Right(exampleProgram))
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        Seq(
          "seti 5 0 1",
          "#ip",
          "#ip x",
          "#ip 9\nseti 5 0 1",
          "#ip 0\nseti 5 0",
          "#ip 0\nfoo 5 0 1",
          "#ip 0\naddr 9 2 3",
        ).forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("example", example).map(part1) == Right(6))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day19.txt").map(input => assertTrue(part1(input) == 1848))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day19.txt").map(input => assertTrue(part2(input) == 22157688)),
  )
  end spec

end Day19Test

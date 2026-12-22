package aoc2024.day24

import aoc2024.util.AocError
import zio.test.*

object Day24Test extends ZIOSpecDefault:

  private val example = """x00: 1
                          |x01: 1
                          |x02: 1
                          |y00: 0
                          |y01: 1
                          |y02: 0
                          |
                          |x00 AND y00 -> z00
                          |x01 XOR y01 -> z01
                          |x02 OR y02 -> z02""".stripMargin

  private val largerExample = """x00: 1
                                |x01: 0
                                |x02: 1
                                |x03: 1
                                |x04: 0
                                |y00: 1
                                |y01: 1
                                |y02: 1
                                |y03: 1
                                |y04: 1
                                |
                                |ntg XOR fgs -> mjb
                                |y02 OR x01 -> tnw
                                |kwq OR kpj -> z05
                                |x00 OR x03 -> fst
                                |tgd XOR rvg -> z01
                                |vdt OR tnw -> bfw
                                |bfw AND frj -> z10
                                |ffh OR nrd -> bqk
                                |y00 AND y03 -> djm
                                |y03 OR y00 -> psh
                                |bqk OR frj -> z08
                                |tnw OR fst -> frj
                                |gnj AND tgd -> z11
                                |bfw XOR mjb -> z00
                                |x03 OR x00 -> vdt
                                |gnj AND wpb -> z02
                                |x04 AND y00 -> kjc
                                |djm OR pbm -> qhw
                                |nrd AND vdt -> hwm
                                |kjc AND fst -> rvg
                                |y04 OR y02 -> fgs
                                |y01 AND x02 -> pbm
                                |ntg OR kjc -> kwq
                                |psh XOR fgs -> tgd
                                |qhw XOR tgd -> z09
                                |pbm OR djm -> kpj
                                |x03 XOR y03 -> ffh
                                |x00 XOR y04 -> ntg
                                |bfw OR bqk -> z06
                                |nrd XOR fgs -> wpb
                                |frj XOR qhw -> z04
                                |bqk OR frj -> z07
                                |y03 OR x01 -> nrd
                                |hwm AND bqk -> z03
                                |tgd XOR rvg -> z12
                                |tnw OR pbm -> gnj""".stripMargin

  def spec: Spec[Any, Any] = suite("Day24")(
    test("parse - official example"):
      val parsed = parse("sample", example)
      assertTrue(parsed.map(_.values.size) == Right(6), parsed.map(_.gates.size) == Right(3))
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(4))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") == Left(AocError.ParseError("sample", "expected wire values and gates"))
      )
    ,
    test("parse - missing blank separator"):
      assertTrue(
        parse("sample", "x00: 1\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "expected a blank line between wire values and gates"))
      )
    ,
    test("parse - empty value section"):
      assertTrue(
        parse("sample", "\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "expected at least one initial wire value"))
      )
    ,
    test("parse - malformed value"):
      assertTrue(
        parse("sample", "x00 1\n\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "line 1: expected a wire value like 'x00: 1'"))
      )
    ,
    test("parse - bad bit"):
      assertTrue(
        parse("sample", "x00: 2\n\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "line 1: expected 0 or 1: 2"))
      )
    ,
    test("parse - invalid wire name"):
      assertTrue(
        parse("sample", "X00: 1\n\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "line 1: invalid wire name: X00"))
      )
    ,
    test("parse - duplicate value"):
      assertTrue(
        parse("sample", "x00: 1\nx00: 0\n\nx00 AND y00 -> z00") ==
          Left(AocError.ParseError("sample", "line 2: duplicate wire value x00"))
      )
    ,
    test("parse - empty gate section"):
      assertTrue(
        parse("sample", "x00: 1\n\n") ==
          Left(AocError.ParseError("sample", "expected at least one gate"))
      )
    ,
    test("parse - malformed gate"):
      assertTrue(
        parse("sample", "x00: 1\n\nx00 AND y00") ==
          Left(AocError.ParseError("sample", "line 3: expected a gate like 'x00 AND y00 -> z00'"))
      )
    ,
    test("parse - unknown operation"):
      assertTrue(
        parse("sample", "x00: 1\n\nx00 NAND y00 -> z00") ==
          Left(AocError.ParseError("sample", "line 3: unknown gate operation: NAND"))
      )
    ,
    test("parse - duplicate gate output"):
      assertTrue(
        parse("sample", "x00: 1\n\nx00 AND y00 -> z00\ny00 OR x00 -> z00") ==
          Left(AocError.ParseError("sample", "line 4: duplicate gate output z00"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day24.txt")
        .map(circuit => assertTrue(circuit.values.size == 90, circuit.gates.size == 222))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day24-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day24-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(4))
    ,
    test("part1 - larger example"):
      assertTrue(parse("sample", largerExample).map(part1) == Right(2024))
    ,
    test("part1 - real input"):
      readFile("inputs/Day24.txt")
        .map(circuit => assertTrue(part1(circuit) == BigInt(56729630917616L)))
    ,
    test("part2 - official example is not an adder"):
      assertTrue(parse("sample", example).map(part2) == Right(None))
    ,
    test("part2 - three-bit adder with swapped intermediate wires"):
      val gates = """x00 XOR y00 -> z00
                    |x00 AND y00 -> c1
                    |x01 XOR y01 -> a1
                    |s1 XOR c1 -> z01
                    |s1 AND c1 -> b1
                    |x01 AND y01 -> s1
                    |a1 OR b1 -> c2
                    |x02 XOR y02 -> s2
                    |s2 XOR c2 -> z02
                    |s2 AND c2 -> b2
                    |x02 AND y02 -> a2
                    |a2 OR b2 -> z03""".stripMargin
      val input = "x00: 1\nx01: 0\nx02: 1\ny00: 0\ny01: 1\ny02: 1\n\n" + gates
      assertTrue(
        parse("sample", input).map(part2).map(_.map(_.map(_.name))) == Right(Some(Seq("a1", "s1")))
      )
    ,
    test("part2 - three-bit adder with swapped output wire"):
      val gates = """x00 XOR y00 -> c1
                    |x00 AND y00 -> z00
                    |x01 XOR y01 -> s1
                    |s1 XOR c1 -> z01
                    |s1 AND c1 -> b1
                    |x01 AND y01 -> a1
                    |a1 OR b1 -> c2
                    |x02 XOR y02 -> s2
                    |s2 XOR c2 -> z02
                    |s2 AND c2 -> b2
                    |x02 AND y02 -> a2
                    |a2 OR b2 -> z03""".stripMargin
      val input = "x00: 1\nx01: 0\nx02: 1\ny00: 0\ny01: 1\ny02: 1\n\n" + gates
      assertTrue(
        parse("sample", input).map(part2).map(_.map(_.map(_.name))) == Right(Some(Seq("c1", "z00")))
      )
    ,
    test("part2 - correct adder needs no swaps"):
      val gates = """x00 XOR y00 -> z00
                    |x00 AND y00 -> c1
                    |x01 XOR y01 -> s1
                    |s1 XOR c1 -> z01
                    |s1 AND c1 -> b1
                    |x01 AND y01 -> a1
                    |a1 OR b1 -> c2
                    |x02 XOR y02 -> s2
                    |s2 XOR c2 -> z02
                    |s2 AND c2 -> b2
                    |x02 AND y02 -> a2
                    |a2 OR b2 -> z03""".stripMargin
      val input = "x00: 1\nx01: 0\nx02: 1\ny00: 0\ny01: 1\ny02: 1\n\n" + gates
      assertTrue(
        parse("sample", input).map(part2).map(_.map(_.map(_.name))) == Right(Some(Seq.empty))
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day24.txt").map { circuit =>
        assertTrue(
          part2(circuit).map(_.map(_.name).mkString(",")) == Some("bjm,hsw,nvr,skf,wkr,z07,z13,z18")
        )
      },
  )
  end spec

end Day24Test

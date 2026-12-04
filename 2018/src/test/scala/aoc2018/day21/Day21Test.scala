package aoc2018.day21

import zio.test.*

object Day21Test extends ZIOSpecDefault:

  private val example = """#ip 2
                          |seti 123 0 3
                          |bani 3 456 3
                          |eqri 3 72 3
                          |addr 3 2 2
                          |seti 0 0 2
                          |seti 0 6 3
                          |bori 3 65536 4
                          |seti 7041048 8 3
                          |bani 4 255 5
                          |addr 3 5 3
                          |bani 3 16777215 3
                          |muli 3 65899 3
                          |bani 3 16777215 3
                          |gtir 256 4 5
                          |addr 5 2 2
                          |addi 2 1 2
                          |seti 27 6 2
                          |seti 0 1 5
                          |addi 5 1 1
                          |muli 1 256 1
                          |gtrr 1 4 1
                          |addr 1 2 2
                          |addi 2 1 2
                          |seti 25 1 2
                          |addi 5 1 5
                          |seti 17 8 2
                          |setr 5 2 4
                          |seti 7 9 2
                          |eqrr 3 0 5
                          |addr 5 2 2
                          |seti 5 3 2""".stripMargin

  def spec: Spec[Any, Any] = suite("Day21")(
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
      assertTrue(parse("example", example).map(part1) == Right(9107763))
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day21.txt").map(input => assertTrue(part1(input) == 9107763))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day21.txt").map(input => assertTrue(part2(input) == 7877093)),
  )
  end spec

end Day21Test

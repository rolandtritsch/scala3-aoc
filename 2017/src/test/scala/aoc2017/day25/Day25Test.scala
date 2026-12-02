package aoc2017.day25

import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val part1Answer = 4769

  private val undefinedStateExample = """Begin in state A.
                                        |Perform a diagnostic checksum after 1 steps.
                                        |
                                        |In state A:
                                        |  If the current value is 0:
                                        |    - Write the value 1.
                                        |    - Move one slot to the right.
                                        |    - Continue with state B.
                                        |  If the current value is 1:
                                        |    - Write the value 0.
                                        |    - Move one slot to the left.
                                        |    - Continue with state B.""".stripMargin

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects a malformed begin line"):
      assertTrue(
        parse("sample", "Start in state A.\nPerform a diagnostic checksum after 1 steps.").isLeft
      )
    ,
    test("parse - rejects a reference to an undefined state"):
      assertTrue(parse("sample", undefinedStateExample).isLeft)
    ,
    test("part1 - example reaches checksum 3"):
      readFile("inputs/Day25Example.txt").map(machine => assertTrue(part1(machine) == 3))
    ,
    test("part1 - real input"):
      readFile("inputs/Day25.txt").map(machine => assertTrue(part1(machine) == part1Answer)),
  )
  end spec

end Day25Test

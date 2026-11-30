package aoc2017.day07

import zio.test.*

object Day07Test extends ZIOSpecDefault:

  private val part1Answer = "uownj"
  private val part2Answer = 596

  def spec: Spec[Any, Any] = suite("Day07")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - accepts valid programs"):
      val input = "pbga (66)\nxhth (57)"
      assertTrue(
        parse("sample", input).map(_.programs.map(_.name)) == Right(Vector("pbga", "xhth"))
      )
    ,
    test("part1 - example from problem"):
      val example = """pbga (66)
                      |xhth (57)
                      |ebii (61)
                      |havc (66)
                      |ktlj (57)
                      |fwft (72) -> ktlj, cntj, xhth
                      |qoyq (66)
                      |padx (45) -> pbga, havc, qoyq
                      |tknk (41) -> ugml, padx, fwft
                      |jptl (61)
                      |ugml (68) -> gyxo, ebii, jptl
                      |gyxo (61)
                      |cntj (57)""".stripMargin
      val input = parse("example", example).toOption.get
      assertTrue(part1(input) == "tknk")
    ,
    test("part2 - example from problem"):
      val example = """pbga (66)
                      |xhth (57)
                      |ebii (61)
                      |havc (66)
                      |ktlj (57)
                      |fwft (72) -> ktlj, cntj, xhth
                      |qoyq (66)
                      |padx (45) -> pbga, havc, qoyq
                      |tknk (41) -> ugml, padx, fwft
                      |jptl (61)
                      |ugml (68) -> gyxo, ebii, jptl
                      |gyxo (61)
                      |cntj (57)""".stripMargin
      val input = parse("example", example).toOption.get
      assertTrue(part2(input) == 60)
    ,
    test("part1 - real input"):
      readFile("inputs/Day07.txt").map(input => assertTrue(part1(input) == part1Answer))
    ,
    test("part2 - real input"):
      readFile("inputs/Day07.txt").map(input => assertTrue(part2(input) == part2Answer)),
  )
  end spec

end Day07Test

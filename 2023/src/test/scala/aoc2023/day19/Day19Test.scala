package aoc2023.day19

import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val example: String = """px{a<2006:qkq,m>2090:A,rfg}
                                  |pv{a>1716:R,A}
                                  |lnx{m>1548:A,A}
                                  |rfg{s<537:gd,x>2440:R,A}
                                  |qs{s>3448:A,lnx}
                                  |qkq{x<1416:A,crn}
                                  |crn{x>2662:A,R}
                                  |in{s<1351:px,qqz}
                                  |qqz{s>2770:qs,m<1801:hdj,R}
                                  |gd{a>3333:R,R}
                                  |hdj{m>838:A,pv}
                                  |
                                  |{x=787,m=2655,a=1222,s=2876}
                                  |{x=1679,m=44,a=2067,s=496}
                                  |{x=2036,m=264,a=79,s=2244}
                                  |{x=2461,m=1339,a=466,s=291}
                                  |{x=2127,m=1623,a=2188,s=1013}""".stripMargin

  private def parsed(input: String): Option[SortingSystem] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse reads the official example"):
      assertTrue(parsed(example).exists(system =>
        system.workflows.size == 11 && system.parts == Seq(
          Part(787, 2655, 1222, 2876),
          Part(1679, 44, 2067, 496),
          Part(2036, 264, 79, 2244),
          Part(2461, 1339, 466, 291),
          Part(2127, 1623, 2188, 1013),
        )
      ))
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects input without a blank separator"):
      assertTrue(parse("test", "in{A}").isLeft)
    ,
    test("parse rejects a workflow whose last rule has a condition"):
      assertTrue(parse("test", "in{x>1:A}\n\n{x=1,m=2,a=3,s=4}").isLeft)
    ,
    test("parse rejects an unknown workflow target"):
      assertTrue(parse("test", "in{x>1:missing,A}\n\n{x=1,m=2,a=3,s=4}").isLeft)
    ,
    test("parse rejects a missing start workflow"):
      assertTrue(parse("test", "other{A}\n\n{x=1,m=2,a=3,s=4}").isLeft)
    ,
    test("parse rejects a workflow cycle"):
      assertTrue(parse("test", "in{x>1:loop,A}\nloop{x>1:in,A}\n\n{x=1,m=2,a=3,s=4}").isLeft)
    ,
    test("parse rejects a malformed part"):
      assertTrue(parse("test", "in{A}\n\n{x=1,m=2,a=3}").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(19114L))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(167409079868000L))
    ,
    test("real input: part1"):
      for
        system <- readFile("inputs/Day19.txt")
        result = part1(system)
      yield assertTrue(result == 319295L)
    ,
    test("real input: part2"):
      for
        system <- readFile("inputs/Day19.txt")
        result = part2(system)
      yield assertTrue(result == 110807725108076L),
  )
  end spec

end Day19Test

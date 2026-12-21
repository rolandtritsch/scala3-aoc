package aoc2021.day12

import zio.test.*

object Day12Test extends ZIOSpecDefault:

  private val exampleSmall = """start-A
                               |start-b
                               |A-c
                               |A-b
                               |b-d
                               |A-end
                               |b-end""".stripMargin

  private val exampleMedium = """dc-end
                                |HN-start
                                |start-kj
                                |dc-start
                                |dc-HN
                                |LN-dc
                                |HN-end
                                |kj-sa
                                |kj-HN
                                |kj-dc""".stripMargin

  private val exampleLarge = """fs-end
                               |he-DX
                               |fs-he
                               |start-DX
                               |pj-DX
                               |end-zg
                               |zg-sl
                               |zg-pj
                               |pj-he
                               |RW-he
                               |fs-DX
                               |pj-RW
                               |zg-RW
                               |start-pj
                               |he-WI
                               |zg-he
                               |pj-fs
                               |start-RW""".stripMargin

  def spec: Spec[Any, Any] = suite("Day12")(
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$exampleSmall\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a blank line")(assertTrue(parse("test", "start-A\n\nA-end").isLeft)),
    test("parse rejects a missing dash")(assertTrue(parse("test", "startA").isLeft)),
    test("parse rejects a mixed-case cave name")(assertTrue(parse("test", "start-Ab").isLeft)),
    test("parse rejects a self-connection")(assertTrue(
      parse("test", "A-A\nstart-A\nA-end").isLeft
    )),
    test("parse rejects input without start")(assertTrue(parse("test", "a-b").isLeft)),
    test("parse rejects input without end")(assertTrue(parse("test", "start-A").isLeft)),
    test("part1 matches the small official example"):
      assertTrue(parse("test", exampleSmall).toOption.exists(input => part1(input) == 10L))
    ,
    test("part1 matches the medium official example"):
      assertTrue(parse("test", exampleMedium).toOption.exists(input => part1(input) == 19L))
    ,
    test("part1 matches the large official example"):
      assertTrue(parse("test", exampleLarge).toOption.exists(input => part1(input) == 226L))
    ,
    test("part2 matches the small official example"):
      assertTrue(parse("test", exampleSmall).toOption.exists(input => part2(input) == 36L))
    ,
    test("part2 matches the medium official example"):
      assertTrue(parse("test", exampleMedium).toOption.exists(input => part2(input) == 103L))
    ,
    test("part2 matches the large official example"):
      assertTrue(parse("test", exampleLarge).toOption.exists(input => part2(input) == 3509L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day12.txt")
        result = part1(input)
      yield assertTrue(result == 4970L)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day12.txt")
        result = part2(input)
      yield assertTrue(result == 137948L),
  )
  end spec

end Day12Test

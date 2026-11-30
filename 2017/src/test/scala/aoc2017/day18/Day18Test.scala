package aoc2017.day18

import zio.test.*

object Day18Test extends ZIOSpecDefault:

  private val part1Answer = 3188L

  private val example = """set a 1
                          |add a 2
                          |mul a a
                          |mod a 5
                          |snd a
                          |set a 0
                          |rcv a
                          |jgz a -1
                          |set a 1
                          |jgz a -2""".stripMargin

  def spec: Spec[Any, Any] = suite("Day18")(
    test("parse - rejects empty input"):
      assertTrue(parse("sample", "").isLeft)
    ,
    test("parse - rejects malformed instruction"):
      assertTrue(parse("sample", "frobnicate a 1 2").isLeft)
    ,
    test("parse - rejects a non-register target"):
      assertTrue(parse("sample", "set 5 1").isLeft)
    ,
    test("part1 - example recovers 4"):
      val input = parse("example", example).toOption.get
      assertTrue(part1(input) == 4L)
    ,
    test("part1 - real input"):
      readFile("inputs/Day18.txt").map(input => assertTrue(part1(input) == part1Answer)),
  )
  end spec

end Day18Test

package aoc2019.day06

import aoc2019.util.AocError
import zio.test.*

object Day06Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day06")(
    test("parse example") {
      val input = """COM)B
                    |B)C
                    |C)D
                    |D)E
                    |E)F
                    |B)G
                    |G)H
                    |D)I
                    |E)J
                    |J)K
                    |K)L""".stripMargin
      val parsed = parse("test", input)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.parent.size == 11)
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects malformed line")(assertTrue(parse("test", "ABC)DEF)GHI").isLeft)),
    test("example: total orbits is 42") {
      val input = """COM)B
                    |B)C
                    |C)D
                    |D)E
                    |E)F
                    |B)G
                    |G)H
                    |D)I
                    |E)J
                    |J)K
                    |K)L""".stripMargin
      val parsed = parse("test", input).toOption.get
      assertTrue(parsed.objects.size == 12) && assertTrue(parsed.parent.size == 11) &&
      assertTrue(part1(parsed) == 42)
    },
    test("singleton: direct orbit only") {
      val input = "COM)A"
      val parsed = parse("test", input).toOption.get
      assertTrue(part1(parsed) == 1) // A orbits COM: 1 orbit
    },
    test("chain of 3") {
      val input = """COM)A
                    |A)B""".stripMargin
      val parsed = parse("test", input).toOption.get
      assertTrue(part1(parsed) == 3) // A=1, B=2
    },
    test("part2 example: K to I needs 4 transfers") {
      val input = """COM)B
                    |B)C
                    |C)D
                    |D)E
                    |E)F
                    |B)G
                    |G)H
                    |D)I
                    |E)J
                    |J)K
                    |K)L
                    |K)YOU
                    |I)SAN""".stripMargin
      val parsed = parse("test", input).toOption.get
      assertTrue(part2(parsed) == 4)
    },
    test("part2: both orbit COM directly — 0 transfers needed") {
      val input = """COM)YOU
                    |COM)SAN""".stripMargin
      val parsed = parse("test", input).toOption.get
      assertTrue(part2(parsed) == 0) // same object, already there
    },
  )
  end spec

end Day06Test

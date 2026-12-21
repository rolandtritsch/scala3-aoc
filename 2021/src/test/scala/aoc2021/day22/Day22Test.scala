package aoc2021.day22

import zio.test.*

object Day22Test extends ZIOSpecDefault:

  private val smallExample = """on x=10..12,y=10..12,z=10..12
                               |on x=11..13,y=11..13,z=11..13
                               |off x=9..11,y=9..11,z=9..11
                               |on x=10..10,y=10..10,z=10..10""".stripMargin

  private val largeExample = """on x=-20..26,y=-36..17,z=-47..7
                               |on x=-20..33,y=-21..23,z=-26..28
                               |on x=-22..28,y=-29..23,z=-38..16
                               |on x=-46..7,y=-6..46,z=-50..-1
                               |on x=-49..1,y=-3..46,z=-24..28
                               |on x=2..47,y=-22..22,z=-23..27
                               |on x=-27..23,y=-28..26,z=-21..29
                               |on x=-39..5,y=-6..47,z=-3..44
                               |on x=-30..21,y=-8..43,z=-13..34
                               |on x=-22..26,y=-27..20,z=-29..19
                               |off x=-48..-32,y=26..41,z=-47..-37
                               |on x=-12..35,y=6..50,z=-50..-2
                               |off x=-48..-32,y=-32..-16,z=-15..-5
                               |on x=-18..26,y=-33..15,z=-7..46
                               |off x=-40..-22,y=-38..-28,z=23..41
                               |on x=-16..35,y=-41..10,z=-47..6
                               |off x=-32..-23,y=11..30,z=-14..3
                               |on x=-49..-5,y=-3..45,z=-29..18
                               |off x=18..30,y=-20..-8,z=-3..13
                               |on x=-41..9,y=-7..43,z=-33..15
                               |on x=-54112..-39298,y=-85059..-49293,z=-27449..7877
                               |on x=967..23432,y=45373..81175,z=27513..53682""".stripMargin

  def spec: Spec[Any, Any] = suite("Day22")(
    test("parse accepts the small example"):
      val parsed = parse("test", smallExample)
      assertTrue(parsed.map(_.steps.length) == Right(4))
    ,
    test("parse accepts surrounding spaces and a trailing newline"):
      assertTrue(parse("test", s"  $smallExample\n").isRight)
    ,
    test("parse rejects a missing axis"):
      assertTrue(parse("test", "on x=1..2,y=3..4").isLeft)
    ,
    test("parse rejects a reversed range"):
      assertTrue(parse("test", "on x=5..2,y=3..4,z=5..6").isLeft)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("part1 matches the small example"):
      assertTrue(parse("test", smallExample).map(part1) == Right(39L))
    ,
    test("part1 matches the large example"):
      assertTrue(parse("test", largeExample).map(part1) == Right(590784L))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day22.txt")
        result = part1(input)
      yield assertTrue(result == 611176L)
    ,
    test("part2 matches the small example"):
      assertTrue(parse("test", smallExample).map(part2) == Right(39L))
    ,
    test("part2 matches the large example"):
      assertTrue(parse("test", largeExample).map(part2) == Right(39769202357779L))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day22.txt")
        result = part2(input)
      yield assertTrue(result == 1201259791805392L),
  )
  end spec

end Day22Test

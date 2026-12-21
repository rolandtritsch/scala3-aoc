package aoc2023.day25

import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example: String = """jqt: rhn xhk nvd
                                  |rsh: frs pzl lsr
                                  |xhk: hfx
                                  |cmg: qnr nvd lhk bvb
                                  |rhn: xhk bvb hfx
                                  |bvb: xhk hfx
                                  |pzl: lsr hfx nvd
                                  |qnr: nvd
                                  |ntq: jqt hfx bvb xhk
                                  |nvd: lhk
                                  |lsr: lhk
                                  |rzs: qnr cmg lsr rsh
                                  |frs: qnr lhk lsr""".stripMargin

  private def parsed(input: String): Option[WiringDiagram] = parse("test", input).toOption

  def spec: Spec[Any, Any] = suite("Day25")(
    test("parse reads the official example"):
      assertTrue(
        parsed(example).map(_.components.length) == Some(15),
        parsed(example).map(_.connections.length) == Some(33),
        parsed(example).flatMap(_.components.headOption) == Some("jqt"),
        parsed(example).flatMap(_.connections.headOption) == Some(Connection("jqt", "rhn")),
      )
    ,
    test("parse accepts a trailing newline"):
      assertTrue(parse("test", s"$example\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a line without a colon"):
      assertTrue(parse("test", "abc def").isLeft)
    ,
    test("parse rejects an empty component name"):
      assertTrue(parse("test", ": abc").isLeft)
    ,
    test("parse rejects a component name with whitespace"):
      assertTrue(parse("test", "a b: c").isLeft)
    ,
    test("parse rejects a line without neighbors"):
      assertTrue(parse("test", "abc:").isLeft)
    ,
    test("parse rejects a self connection"):
      assertTrue(parse("test", "abc: abc").isLeft)
    ,
    test("parse rejects a duplicate connection in either order"):
      assertTrue(parse("test", "abc: xyz\nxyz: abc").isLeft)
    ,
    test("parse rejects a blank line"):
      assertTrue(parse("test", "abc: xyz\n\nxyz: abc").isLeft)
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).flatMap(part1) == Some(54L))
    ,
    test("part1 returns None when no three-wire cut exists"):
      assertTrue(parse("test", "a: b\nb: c").toOption.flatMap(part1) == None)
    ,
    test("part1 finds a three-wire cut between two dense clusters"):
      assertTrue(
        parse(
          "test",
          "a: b c d e\nb: c d e\nc: d e f g h\nd: e\nf: g h i j\ng: h i j\nh: i j\ni: j",
        ).toOption.flatMap(part1) == Some(25L)
      )
    ,
    test("part1 returns None for a two-wire cut"):
      assertTrue(parse("test", "a: b\na: c\nc: b").toOption.flatMap(part1) == None)
    ,
    test("real input: part1"):
      for
        diagram <- readFile("inputs/Day25.txt")
        result = part1(diagram)
      yield assertTrue(result == Some(543036L)),
  )
  end spec

end Day25Test

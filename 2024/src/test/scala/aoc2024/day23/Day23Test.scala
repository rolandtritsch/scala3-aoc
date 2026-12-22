package aoc2024.day23

import aoc2024.util.AocError
import zio.test.*

object Day23Test extends ZIOSpecDefault:

  private val example = """kh-tc
                          |qp-kh
                          |de-cg
                          |ka-co
                          |yn-aq
                          |qp-ub
                          |cg-tb
                          |vc-aq
                          |tb-ka
                          |wh-tc
                          |yn-cg
                          |kh-ub
                          |ta-co
                          |de-co
                          |tc-td
                          |tb-wq
                          |wh-td
                          |ta-ka
                          |td-qp
                          |aq-cg
                          |wq-ub
                          |ub-vc
                          |de-ta
                          |wq-aq
                          |wq-vc
                          |wh-yn
                          |ka-de
                          |kh-ta
                          |co-tc
                          |wh-qp
                          |tb-vc
                          |td-yn""".stripMargin

  def spec: Spec[Any, Any] = suite("Day23")(
    test("parse - example network"):
      val parsed = parse("sample", example)
      assertTrue(
        parsed.map(_.neighbors.size) == Right(16),
        parsed.map(_.neighbors.get(Computer("ka"))) ==
          Right(Some(Set(Computer("co"), Computer("de"), Computer("ta"), Computer("tb")))),
      )
    ,
    test("parse - trailing newline ignored"):
      assertTrue(parse("sample", example + "\n").map(part1) == Right(7))
    ,
    test("parse - blank input"):
      assertTrue(
        parse("sample", "") ==
          Left(AocError.ParseError("sample", "expected at least one connection"))
      )
    ,
    test("parse - empty line"):
      assertTrue(
        parse("sample", "kh-tc\n\nqp-ub") ==
          Left(AocError.ParseError("sample", "line 2: empty line"))
      )
    ,
    test("parse - malformed line"):
      assertTrue(
        parse("sample", "kh-t") ==
          Left(AocError.ParseError("sample", "line 1: expected a connection like 'kh-tc'"))
      )
    ,
    test("parse - uppercase name"):
      assertTrue(
        parse("sample", "KH-tc") == Left(
          AocError.ParseError("sample", "line 1: computer names must be two lowercase letters")
        )
      )
    ,
    test("parse - whitespace"):
      assertTrue(
        parse("sample", "kh-tc ") ==
          Left(AocError.ParseError("sample", "line 1: unexpected whitespace at column 6"))
      )
    ,
    test("parse - self connection"):
      assertTrue(
        parse("sample", "kh-kh") ==
          Left(AocError.ParseError("sample", "line 1: connection links a computer to itself"))
      )
    ,
    test("readFile - real input"):
      readFile("inputs/Day23.txt").map(network => assertTrue(network.neighbors.size == 520))
    ,
    test("readFile - missing resource"):
      readFile("inputs/Day23-missing.txt").either.map(result =>
        assertTrue(result.left.exists {
          case AocError.FileReadError("inputs/Day23-missing.txt", _) => true
          case _                                                     => false
        })
      )
    ,
    test("part1 - official example"):
      assertTrue(parse("sample", example).map(part1) == Right(7))
    ,
    test("part1 - triangle without t"):
      assertTrue(parse("sample", "ab-ac\nab-bc\nac-bc").map(part1) == Right(0))
    ,
    test("part1 - triangle with t"):
      assertTrue(parse("sample", "ta-bc\nta-de\nbc-de").map(part1) == Right(1))
    ,
    test("part1 - no triangle"):
      assertTrue(parse("sample", "ab-cd\ncd-ef").map(part1) == Right(0))
    ,
    test("part1 - real input"):
      readFile("inputs/Day23.txt").map(network => assertTrue(part1(network) == 1218))
    ,
    test("part2 - official example"):
      assertTrue(parse("sample", example).map(part2) == Right("co,de,ka,ta"))
    ,
    test("part2 - single connection"):
      assertTrue(parse("sample", "ab-cd").map(part2) == Right("ab,cd"))
    ,
    test("part2 - prefers the largest clique"):
      assertTrue(
        parse("sample", "ab-ac\nab-bc\nac-bc\ncd-ef").map(part2) == Right("ab,ac,bc"),
        parse("sample", "ab-ac\nab-bc\nac-bc\ncd-ef").map(largestClique(_).size) == Right(3),
      )
    ,
    test("part2 - real input"):
      readFile("inputs/Day23.txt")
        .map(network => assertTrue(part2(network) == "ah,ap,ek,fj,fr,jt,ka,ln,me,mp,qa,ql,zg")),
  )
  end spec

end Day23Test

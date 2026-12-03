package aoc2018.day20

import zio.test.*

object Day20Test extends ZIOSpecDefault:

  private val examples = Seq(
    "^WNE$" -> 3,
    "^ENWWW(NEEE|SSE(EE|N))$" -> 10,
    "^ENNWSWW(NEWS|)SSSEEN(WNSE|)EE(SWEN|)NNN$" -> 18,
    "^ESSWWN(E|NNENN(EESS(WNSE|)SSS|WWWSSSSE(SW|NNNE)))$" -> 23,
    "^WSSEESWWWNW(S|NENNEEEENN(ESSSSW(NWSW|SSEN)|WSWWN(E|WWS(E|SS))))$" -> 31,
  )

  def spec: Spec[Any, Any] = suite("Day20")(
    test("parse - official examples"):
      assertTrue(examples.forall { case (raw, _) => parse("example", raw).isRight })
    ,
    test("parse - rejects malformed input"):
      assertTrue(
        Seq("WNE", "^WNE", "WNE$", "^WNE$extra", "^W(N$", "^W|N$", "^WX$")
          .forall(input => parse("sample", input).isLeft)
      )
    ,
    test("part1 - official examples"):
      assertTrue(examples.forall { case (raw, expected) =>
        parse("example", raw).map(part1) == Right(expected)
      })
    ,
    test("readFile - part1 answer"):
      readFile("inputs/Day20.txt").map(input => assertTrue(part1(input) == 3469))
    ,
    test("readFile - part2 answer"):
      readFile("inputs/Day20.txt").map(input => assertTrue(part2(input) == 8780)),
  )
  end spec

end Day20Test

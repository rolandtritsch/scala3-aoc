package aoc2022.day13

import zio.test.*

object Day13Test extends ZIOSpecDefault:

  private val example = """[1,1,3,1,1]
                          |[1,1,5,1,1]
                          |
                          |[[1],[2,3,4]]
                          |[[1],4]
                          |
                          |[9]
                          |[[8,7,6]]
                          |
                          |[[4,4],4,4]
                          |[[4,4],4,4,4]
                          |
                          |[7,7,7,7]
                          |[7,7,7]
                          |
                          |[]
                          |[3]
                          |
                          |[[[]]]
                          |[[]]
                          |
                          |[1,[2,[3,[4,[5,6,7]]]],8,9]
                          |[1,[2,[3,[4,[5,6,0]]]],8,9]""".stripMargin

  private def parsed(input: String): Option[Input] = parse("test", input).toOption

  private val integer = PacketValue.Integer.apply

  def spec: Spec[Any, Any] = suite("Day13")(
    test("parse reads the official example pairs"):
      val result = parsed(example)
      assertTrue(result.exists(_.pairs.size == 8)) && assertTrue(
        result.flatMap(_.pairs.headOption).map(_.left) ==
          Some(Packet(Seq(integer(1), integer(1), integer(3), integer(1), integer(1))))
      ) && assertTrue(
        result.flatMap(_.pairs.drop(1).headOption).map(_.left) == Some(Packet(Seq(
          PacketValue.Nested(Seq(integer(1))),
          PacketValue.Nested(Seq(integer(2), integer(3), integer(4))),
        )))
      )
    ,
    test("parse reads empty and nested empty lists"):
      val pairs = parsed(example).map(_.pairs).getOrElse(Seq.empty)
      assertTrue(pairs.lift(5).map(_.left) == Some(Packet(Seq.empty))) && assertTrue(
        pairs.lift(6).map(_.left) ==
          Some(Packet(Seq(PacketValue.Nested(Seq(PacketValue.Nested(Seq.empty))))))
      )
    ,
    test("parse accepts surrounding whitespace, inner spaces and a trailing newline"):
      assertTrue(parse("test", "  [1 , 2]  \n [ 3 ]\n").isRight)
    ,
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects a block with one packet line"):
      assertTrue(parse("test", "[1]").isLeft)
    ,
    test("parse rejects a block with three packet lines"):
      assertTrue(parse("test", "[1]\n[2]\n[3]").isLeft)
    ,
    test("parse rejects blocks missing the blank-line separator"):
      assertTrue(parse("test", "[1]\n\n[2]").isLeft)
    ,
    test("parse rejects a packet that is not a list"):
      assertTrue(parse("test", "1\n[2]").isLeft)
    ,
    test("parse rejects an unclosed list"):
      assertTrue(parse("test", "[1\n[2]").isLeft)
    ,
    test("parse rejects a trailing comma"):
      assertTrue(parse("test", "[1,]\n[2]").isLeft)
    ,
    test("parse rejects trailing input after a packet"):
      assertTrue(parse("test", "[1]x\n[2]").isLeft)
    ,
    test("parse rejects a non-integer value"):
      assertTrue(parse("test", "[a]\n[2]").isLeft)
    ,
    test("parse rejects a negative value"):
      assertTrue(parse("test", "[-1]\n[2]").isLeft)
    ,
    test("compare orders plain integers"):
      assertTrue(compare(integer(1), integer(2)) == Comparison.LeftSmaller) &&
      assertTrue(compare(integer(2), integer(1)) == Comparison.RightSmaller) &&
      assertTrue(compare(integer(2), integer(2)) == Comparison.Equal)
    ,
    test("compare wraps a lone integer in a list when the other side is a list"):
      assertTrue(
        compare(integer(3), PacketValue.Nested(Seq(integer(2)))) == Comparison.RightSmaller
      ) && assertTrue(compare(PacketValue.Nested(Seq(integer(1))), integer(1)) == Comparison.Equal)
    ,
    test("compare prefers the list that runs out of items first"):
      assertTrue(
        compare(PacketValue.Nested(Seq.empty), PacketValue.Nested(Seq(integer(0)))) ==
          Comparison.LeftSmaller
      ) && assertTrue(
        compare(
          PacketValue.Nested(Seq(integer(7), integer(7), integer(7))),
          PacketValue.Nested(Seq(integer(7), integer(7))),
        ) == Comparison.RightSmaller
      )
    ,
    test("compare matches every official example pair"):
      val expected = Seq(
        Comparison.LeftSmaller,
        Comparison.LeftSmaller,
        Comparison.RightSmaller,
        Comparison.LeftSmaller,
        Comparison.RightSmaller,
        Comparison.LeftSmaller,
        Comparison.RightSmaller,
        Comparison.RightSmaller,
      )
      assertTrue(parsed(example).exists(input =>
        input.pairs.map(pair => comparePackets(pair.left, pair.right)) == expected
      ))
    ,
    test("part1 matches the official example"):
      assertTrue(parsed(example).map(part1) == Some(13))
    ,
    test("part2 matches the official example"):
      assertTrue(parsed(example).map(part2) == Some(140))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day13.txt")
        result = part1(input)
      yield assertTrue(result == 6070)
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day13.txt")
        result = part2(input)
      yield assertTrue(result == 20758),
  )
  end spec

end Day13Test

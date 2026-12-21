package aoc2021.day16

import zio.test.*

object Day16Test extends ZIOSpecDefault:

  /** A single literal value packet; the extra trailing bits are hexadecimal padding. */
  private val literalExample = "D2FE28"

  /** An operator packet announcing its sub-packets by bit length. */
  private val bitLengthExample = "38006F45291200"

  /** An operator packet announcing its sub-packets by count. */
  private val packetCountExample = "EE00D40C823060"

  def spec: Spec[Any, Any] = suite("Day16")(
    test("parse decodes the official literal example"):
      assertTrue(
        parse("test", literalExample) == Right(Packet.Literal(versionFromInt(6), BigInt(2021)))
      )
    ,
    test("parse decodes the official bit-length operator example"):
      assertTrue(
        parse("test", bitLengthExample) == Right(Packet.Operator(
          versionFromInt(1),
          OperatorType.LessThan,
          Seq(
            Packet.Literal(versionFromInt(6), BigInt(10)),
            Packet.Literal(versionFromInt(2), BigInt(20)),
          ),
        ))
      )
    ,
    test("parse decodes the official packet-count operator example"):
      assertTrue(
        parse("test", packetCountExample) == Right(Packet.Operator(
          versionFromInt(7),
          OperatorType.Maximum,
          Seq(
            Packet.Literal(versionFromInt(2), BigInt(1)),
            Packet.Literal(versionFromInt(4), BigInt(2)),
            Packet.Literal(versionFromInt(1), BigInt(3)),
          ),
        ))
      )
    ,
    test("parse ignores whitespace and accepts lowercase hexadecimal digits"):
      assertTrue(parse("test", "  d2fe\n28 \n") == parse("test", literalExample))
    ,
    test("parse rejects an empty transmission"):
      assertTrue(parse("test", "  \n").isLeft)
    ,
    test("parse rejects an invalid hexadecimal digit"):
      assertTrue(parse("test", "D2FE2X").isLeft)
    ,
    test("parse rejects a truncated packet header"):
      assertTrue(parse("test", "0").isLeft)
    ,
    test("parse rejects a truncated literal group"):
      assertTrue(parse("test", "D2FE").isLeft)
    ,
    test("parse rejects an operator whose length type ID is missing"):
      assertTrue(parse("test", "38").isLeft)
    ,
    test("part1 matches the official version sum examples"):
      val examples = Seq(
        literalExample -> 6,
        bitLengthExample -> 9,
        packetCountExample -> 14,
        "8A004A801A8002F478" -> 16,
        "620080001611562C8802118E34" -> 12,
        "C0015000016115A2E0802F182340" -> 23,
        "A0016C880162017C3686B18A3D4780" -> 31,
      )
      assertTrue(examples.forall { case (hex, expected) =>
        parse("test", hex).map(part1) == Right(expected)
      })
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day16.txt")
        result = part1(input)
      yield assertTrue(result == 957),
  )
  end spec

end Day16Test

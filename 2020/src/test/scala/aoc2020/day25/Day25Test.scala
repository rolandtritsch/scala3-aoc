package aoc2020.day25

import aoc2020.util.AocError
import zio.test.*

object Day25Test extends ZIOSpecDefault:

  private val example: String = "5764801\n17807724"

  def spec: Spec[Any, AocError] = suite("Day25")(
    test("parse reads the card and door public keys") {
      val parsed = parse("test", example)
      val keys = parsed.toOption
        .map(input => (publicKeyValue(input.cardPublicKey), publicKeyValue(input.doorPublicKey)))
      assertTrue(keys == Some((5764801L, 17807724L)))
    },
    test("parse ignores surrounding whitespace and a trailing newline") {
      val parsed = parse("test", "  5764801 \n 17807724\n\n")
      val keys = parsed.toOption
        .map(input => (publicKeyValue(input.cardPublicKey), publicKeyValue(input.doorPublicKey)))
      assertTrue(keys == Some((5764801L, 17807724L)))
    },
    test("parse rejects empty input")(assertTrue(parse("test", "  \n").isLeft)),
    test("parse rejects a single public key")(assertTrue(parse("test", "5764801\n").isLeft)),
    test("parse rejects a third public key") {
      assertTrue(parse("test", "5764801\n17807724\n1").isLeft)
    },
    test("parse rejects a non-numeric public key")(assertTrue(parse("test", "5764801\nx").isLeft)),
    test("parse rejects zero")(assertTrue(parse("test", "0\n17807724").isLeft)),
    test("parse rejects a key at or above the modulus") {
      assertTrue(parse("test", "5764801\n20201227").isLeft)
    },
    test("loopSizeFor recovers the official example loop sizes") {
      val cardLoop = loopSizeFor(publicKey(5764801L)).map(loopSizeValue)
      val doorLoop = loopSizeFor(publicKey(17807724L)).map(loopSizeValue)
      assertTrue(cardLoop == Some(8) && doorLoop == Some(11))
    },
    test("publicKeyFor derives the official example public keys from those loop sizes") {
      val cardKey = publicKeyValue(publicKeyFor(loopSize(8)))
      val doorKey = publicKeyValue(publicKeyFor(loopSize(11)))
      assertTrue(cardKey == 5764801L && doorKey == 17807724L)
    },
    test("part1 matches the official example") {
      val parsed = parse("test", example)
      val result = parsed.toOption.flatMap(part1).map(encryptionKeyValue)
      assertTrue(result == Some(14897079L))
    },
    test("real input: part1") {
      for
        input <- readFile("inputs/Day25.txt")
        result = part1(input)
      yield assertTrue(result.map(encryptionKeyValue) == Some(296776L))
    },
  )
  end spec

end Day25Test

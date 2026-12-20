package aoc2020.day25

import aoc2020.util.AocError

/** Parse the input's two public keys: whitespace only around the card's and the door's key. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val tokens = input.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.length != 2 then
    Left(AocError.ParseError(filename, s"expected two public keys, got ${tokens.length}"))
  else
    for
      cardKey <- parsePublicKey(filename, tokens(0), 1)
      doorKey <- parsePublicKey(filename, tokens(1), 2)
    yield Input(cardKey, doorKey)
end parse

private[day25] def parsePublicKey(
    filename: String,
    token: String,
    position: Int,
): Either[AocError, PublicKey] = token.toLongOption.filter(value => value > 0 && value < modulus)
  .toRight(AocError.ParseError(
    filename,
    s"public key $position: expected an integer in 1..${modulus - 1}, got \"$token\"",
  )).map(publicKey)
end parsePublicKey

package aoc2017.day16

import aoc2017.util.AocError
import aoc2017.util.readResource
import zio.*

/** Load and validate Day16 input: the comma-separated list of dance moves. */
def readFile(filename: String): ZIO[Any, AocError, Seq[Move]] = readResource(filename)(parse)

def parse(filename: String, input: String): Either[AocError, Seq[Move]] =
  val trimmed = input.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, "expected a non-empty dance"))
  else parseMoves(filename, trimmed.split(',').toSeq)

private def parseMoves(filename: String, tokens: Seq[String]): Either[AocError, Seq[Move]] = tokens
  .indices.foldLeft[Either[AocError, Vector[Move]]](Right(Vector.empty)) { (acc, index) =>
    for
      moves <- acc
      move <- parseMove(filename, tokens(index), index + 1)
    yield moves :+ move
  }
end parseMoves

private def parseMove(filename: String, token: String, position: Int): Either[AocError, Move] =
  token.headOption match
    case Some('s') => parseSpin(filename, token, position)
    case Some('x') => parseExchange(filename, token, position)
    case Some('p') => parsePartner(filename, token, position)
    case _         =>
      Left(AocError.ParseError(filename, s"unrecognized move '$token' at position $position"))
end parseMove

private def parseSpin(filename: String, token: String, position: Int): Either[AocError, Move] =
  token.drop(1).toIntOption match
    case Some(size) if size >= 1 && size < programCount => Right(Move.Spin(size))
    case _ => Left(AocError.ParseError(filename, s"invalid spin '$token' at position $position"))

private def parseExchange(filename: String, token: String, position: Int): Either[AocError, Move] =
  for (a, b) <- parseIndexPair(filename, token, position) yield Move.Exchange(a, b)

private def parsePartner(filename: String, token: String, position: Int): Either[AocError, Move] =
  for (a, b) <- parseNamePair(filename, token, position) yield Move.Partner(a, b)

private def parseIndexPair(
    filename: String,
    token: String,
    position: Int,
): Either[AocError, (Int, Int)] =
  for
    (left, right) <- parseParts(filename, token, position, "exchange")
    a <- parseIndex(filename, left, token, position)
    b <- parseIndex(filename, right, token, position)
  yield (a, b)
end parseIndexPair

private def parseNamePair(
    filename: String,
    token: String,
    position: Int,
): Either[AocError, (Char, Char)] =
  for
    (left, right) <- parseParts(filename, token, position, "partner")
    a <- parseName(filename, left, token, position)
    b <- parseName(filename, right, token, position)
  yield (a, b)
end parseNamePair

private def parseParts(
    filename: String,
    token: String,
    position: Int,
    kind: String,
): Either[AocError, (String, String)] = token.drop(1).split('/').toSeq match
  case Seq(left, right) => Right((left, right))
  case _ => Left(AocError.ParseError(filename, s"invalid $kind '$token' at position $position"))
end parseParts

private def parseIndex(
    filename: String,
    part: String,
    token: String,
    position: Int,
): Either[AocError, Int] = part.toIntOption match
  case Some(i) if i >= 0 && i < programCount => Right(i)
  case _                                     => Left(
      AocError.ParseError(filename, s"invalid position '$part' in '$token' at position $position")
    )
end parseIndex

private def parseName(
    filename: String,
    part: String,
    token: String,
    position: Int,
): Either[AocError, Char] = part.toList match
  case List(c) if programNames.contains(c) => Right(c)
  case _                                   => Left(
      AocError
        .ParseError(filename, s"invalid program name '$part' in '$token' at position $position")
    )
end parseName

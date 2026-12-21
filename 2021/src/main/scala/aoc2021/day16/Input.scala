package aoc2021.day16

import scala.annotation.tailrec

import aoc2021.util.AocError

/** Decode the single outermost packet of a hexadecimal BITS transmission.
  *
  * Extra zero bits that the hexadecimal encoding appends after the outermost packet are not part of
  * the transmission and are ignored.
  */
def parse(filename: String, input: String): Either[AocError, Packet] =
  for
    bits <- hexToBits(filename, input)
    parsed <- parsePacket(filename, bits, 0)
  yield parsed._1

/** Decode the packet starting at `offset`, returning it with the offset just past its last bit. */
private[day16] def parsePacket(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
): Either[AocError, (Packet, Int)] =
  for
    header <- readBits(filename, bits, offset, 6, "packet header")
    version = versionFromInt(bitsToInt(header.take(3)))
    typeId = bitsToInt(header.drop(3))
    parsed <- parseBody(filename, bits, offset + 6, version, typeId)
  yield parsed
end parsePacket

/** Decode a packet body, which is a literal value for type ID 4 and an operator otherwise. */
private def parseBody(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    version: Version,
    typeId: Int,
): Either[AocError, (Packet, Int)] =
  if typeId == literalTypeId then parseLiteral(filename, bits, offset, version)
  else
    operatorType(typeId).toRight(AocError.ParseError(filename, s"unknown packet type ID $typeId"))
      .flatMap(operation => parseOperator(filename, bits, offset, version, operation))
end parseBody

/** Read `count` bits at `offset` as the named packet field. */
private def readBits(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    count: Int,
    field: String,
): Either[AocError, Vector[Bit]] =
  if offset < 0 || offset + count > bits.length then
    Left(AocError.ParseError(
      filename,
      s"bit $offset: expected $count bits for $field, found ${bits.length - offset}",
    ))
  else Right(bits.slice(offset, offset + count))
end readBits

/** Decode a literal value from four-bit groups prefixed by a continuation bit. */
private def parseLiteral(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    version: Version,
): Either[AocError, (Packet, Int)] =
  @tailrec
  def loop(position: Int, value: BigInt): Either[AocError, (BigInt, Int)] =
    readBits(filename, bits, position, 5, "literal group") match
      case Left(error)                      => Left(error)
      case Right(continuation +: valueBits) =>
        val nextValue = value * 16 + bitsToInt(valueBits)
        if continuation == Bit.One then loop(position + 5, nextValue)
        else Right((nextValue, position + 5))
      case Right(_) =>
        Left(AocError.ParseError(filename, s"bit $position: expected a 5-bit literal group"))
  end loop

  loop(offset, BigInt(0)).map { case (value, end) => (Packet.Literal(version, value), end) }
end parseLiteral

/** Decode an operator packet's length type ID and the sub-packets it announces. */
private def parseOperator(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    version: Version,
    operation: OperatorType,
): Either[AocError, (Packet, Int)] =
  for
    lengthTypeBits <- readBits(filename, bits, offset, 1, "length type ID")
    lengthTypeId = bitsToInt(lengthTypeBits)
    parsed <- lengthTypeId match
      case 0 => parseByBitLength(filename, bits, offset + 1, version, operation)
      case 1 => parseByPacketCount(filename, bits, offset + 1, version, operation)
      case _ =>
        Left(AocError.ParseError(filename, s"bit $offset: invalid length type ID $lengthTypeId"))
    _ <- parsed._1 match
      case Packet.Operator(_, parsedOperation, children) =>
        validateChildren(filename, offset, parsedOperation, children)
      case Packet.Literal(_, _) =>
        Left(AocError.ParseError(filename, s"bit $offset: expected an operator packet"))
  yield parsed
end parseOperator

/** Check that an operator packet's sub-packet count matches what its operation requires. */
private def validateChildren(
    filename: String,
    offset: Int,
    operation: OperatorType,
    children: Seq[Packet],
): Either[AocError, Unit] =
  val comparisons = operation match
    case OperatorType.GreaterThan | OperatorType.LessThan | OperatorType.EqualTo => true
    case OperatorType.Sum | OperatorType.Product | OperatorType.Minimum | OperatorType.Maximum =>
      false
  val valid = children.nonEmpty && (!comparisons || children.length == 2)
  if valid then Right(())
  else
    Left(AocError.ParseError(filename, s"bit $offset: invalid sub-packet count ${children.length}"))
end validateChildren

/** Decode the sub-packets that together occupy exactly the announced number of bits. */
private def parseByBitLength(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    version: Version,
    operation: OperatorType,
): Either[AocError, (Packet, Int)] =
  for
    lengthBits <- readBits(filename, bits, offset, 15, "sub-packet bit length")
    bitLength = bitsToInt(lengthBits)
    start = offset + 15
    end = start + bitLength
    children <-
      if end > bits.length then
        Left(AocError.ParseError(
          filename,
          s"bit $offset: sub-packet bit length $bitLength overruns the transmission",
        ))
      else parseUntil(filename, bits, start, end)
  yield (Packet.Operator(version, operation, children._1), children._2)
end parseByBitLength

/** Decode sub-packets until exactly `end` bits have been consumed. */
private def parseUntil(
    filename: String,
    bits: Vector[Bit],
    start: Int,
    end: Int,
): Either[AocError, (Seq[Packet], Int)] =
  if start == end then Right((Vector.empty, start))
  else
    parsePacket(filename, bits, start).flatMap { case (packet, next) =>
      if next > end then
        Left(AocError.ParseError(
          filename,
          s"bit $start: sub-packet ends at bit $next, past the declared end $end",
        ))
      else
        parseUntil(filename, bits, next, end).map { case (rest, finalPosition) =>
          (packet +: rest, finalPosition)
        }
    }
end parseUntil

/** Decode exactly the announced number of sub-packets. */
private def parseByPacketCount(
    filename: String,
    bits: Vector[Bit],
    offset: Int,
    version: Version,
    operation: OperatorType,
): Either[AocError, (Packet, Int)] =
  for
    countBits <- readBits(filename, bits, offset, 11, "sub-packet count")
    count = bitsToInt(countBits)
    children <- parseCount(filename, bits, offset + 11, count)
  yield (Packet.Operator(version, operation, children._1), children._2)
end parseByPacketCount

/** Decode `count` consecutive sub-packets starting at `start`. */
private def parseCount(
    filename: String,
    bits: Vector[Bit],
    start: Int,
    count: Int,
): Either[AocError, (Seq[Packet], Int)] =
  if count == 0 then Right((Vector.empty, start))
  else
    parsePacket(filename, bits, start).flatMap { case (packet, next) =>
      parseCount(filename, bits, next, count - 1).map { case (rest, finalPosition) =>
        (packet +: rest, finalPosition)
      }
    }
end parseCount

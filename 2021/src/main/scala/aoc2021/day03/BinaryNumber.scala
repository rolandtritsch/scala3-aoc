package aoc2021.day03

/** A diagnostic report number: a non-empty sequence of bits, most significant first. */
opaque type BinaryNumber = Seq[Bit]

/** Parse a non-empty string of `0`/`1` characters into a binary number. */
private[day03] def parseBinaryNumber(text: String): Option[BinaryNumber] =
  if text.isEmpty then None
  else
    text.foldLeft[Option[Seq[Bit]]](Some(Seq.empty)) { (accumulated, char) =>
      for
        bits <- accumulated
        bit <- parseBit(char)
      yield bits :+ bit
    }
end parseBinaryNumber

/** Number of bits in a diagnostic report number. */
private[day03] def binaryNumberWidth(number: BinaryNumber): Int = number.length

/** Bit at a zero-based column index, most significant bit first, if the index is in range. */
private[day03] def binaryNumberBit(number: BinaryNumber, index: Int): Option[Bit] = number
  .lift(index)

/** Bits of a binary number, most significant first. */
private[day03] def binaryNumberBits(number: BinaryNumber): Seq[Bit] = number

/** Decimal value of a sequence of bits, most significant first. */
private[day03] def binaryValue(bits: Seq[Bit]): Int = bits
  .foldLeft(0)((value, bit) => value * 2 + bitValue(bit))

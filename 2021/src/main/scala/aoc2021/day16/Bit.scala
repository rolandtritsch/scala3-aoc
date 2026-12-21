package aoc2021.day16

import aoc2021.util.AocError

/** A single binary digit of the BITS transmission. */
enum Bit:
  case Zero, One
end Bit

/** The numeric value of a bit, 0 for `Zero` and 1 for `One`. */
private[day16] def bitValue(bit: Bit): Int = bit match
  case Bit.Zero => 0
  case Bit.One  => 1

/** Convert a hexadecimal transmission into bits, four most-significant bits per digit.
  *
  * Whitespace has no meaning in the hexadecimal encoding, so it is ignored.
  */
private[day16] def hexToBits(filename: String, hex: String): Either[AocError, Vector[Bit]] =
  val digits = hex.filterNot(_.isWhitespace)
  if digits.isEmpty then Left(AocError.ParseError(filename, "expected a hexadecimal transmission"))
  else
    digits.zipWithIndex.foldLeft[Either[AocError, Vector[Bit]]](Right(Vector.empty)) {
      case (accumulated, (digit, index)) =>
        for
          bits <- accumulated
          nibble <- hexNibble(filename, digit, index)
        yield bits ++ nibble
    }
end hexToBits

/** The four bits of one hexadecimal digit, most significant bit first. */
private def hexNibble(filename: String, digit: Char, index: Int): Either[AocError, Vector[Bit]] =
  hexValue(digit).map(value =>
    (3 to 0 by -1).map(shift => if ((value >> shift) & 1) == 1 then Bit.One else Bit.Zero).toVector
  ).toRight(AocError.ParseError(
    filename,
    s"character ${index + 1}: invalid hexadecimal digit '$digit'",
  ))
end hexNibble

/** The numeric value 0 through 15 of one hexadecimal digit, or `None` if it is not one. */
private def hexValue(digit: Char): Option[Int] =
  if digit >= '0' && digit <= '9' then Some(digit - '0')
  else if digit >= 'A' && digit <= 'F' then Some(digit - 'A' + 10)
  else Option.when(digit >= 'a' && digit <= 'f')(digit - 'a' + 10)

/** Read a big-endian binary number, most significant bit first. */
private[day16] def bitsToInt(bits: Seq[Bit]): Int = bits
  .foldLeft(0)((accumulated, next) => accumulated * 2 + bitValue(next))

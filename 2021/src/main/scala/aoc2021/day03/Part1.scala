package aoc2021.day03

import aoc2021.util.AocError

/** Decimal value of a fixed-width bit sequence, most significant bit first. */
private def binaryValue(bits: Seq[Bit]): Int = bits
  .foldLeft(0)((value, bit) => value * 2 + bitValue(bit))

/** The bit that appears more often in one column, or None when the column is tied. */
private def majorityBit(ones: Int, total: Int): Option[Bit] =
  val zeros = total - ones
  if ones > zeros then Some(Bit.One) else Option.when(zeros > ones)(Bit.Zero)

/** Multiply the gamma (most common bit per column) and epsilon (least common bit) rates. */
def part1(input: Input): Either[AocError, Int] =
  val total = input.numbers.length
  (0 until input.width).foldLeft[Either[AocError, Seq[Bit]]](Right(Seq.empty)) { (result, column) =>
    for
      bits <- result
      ones = input.numbers.count(number => binaryNumberBit(number, column).contains(Bit.One))
      bit <- majorityBit(ones, total)
        .toRight(AocError.ValidationError(s"column $column has no most common bit"))
    yield bits :+ bit
  }.map { gammaBits =>
    val epsilonBits = gammaBits.map(flipBit)
    binaryValue(gammaBits) * binaryValue(epsilonBits)
  }
end part1

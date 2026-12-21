package aoc2021.day03

import scala.annotation.tailrec

import aoc2021.util.AocError

/** Next bit to keep for a rating, resolving ties per the puzzle rules. */
private def ratingBit(rating: Rating, ones: Int, zeros: Int): Bit = rating match
  case Rating.Oxygen => if ones >= zeros then Bit.One else Bit.Zero
  case Rating.Co2    => if zeros <= ones then Bit.Zero else Bit.One

/** Filter the report down to one rating, or None when no number can be selected. */
private def selectRating(
    numbers: Seq[BinaryNumber],
    width: Int,
    rating: Rating,
): Option[BinaryNumber] =
  @tailrec
  def loop(candidates: Seq[BinaryNumber], column: Int): Option[BinaryNumber] =
    if candidates.isEmpty then None
    else if candidates.length == 1 || column >= width then candidates.headOption
    else
      val ones = candidates.count(number => binaryNumberBit(number, column).contains(Bit.One))
      val zeros = candidates.length - ones
      val target = ratingBit(rating, ones, zeros)
      val matching = candidates.filter(number => binaryNumberBit(number, column).contains(target))
      loop(matching, column + 1)
  end loop
  loop(numbers, 0)
end selectRating

/** Multiply the oxygen generator rating and CO2 scrubber rating. */
def part2(input: Input): Either[AocError, Int] =
  for
    oxygen <- selectRating(input.numbers, input.width, Rating.Oxygen)
      .toRight(AocError.ValidationError("no oxygen generator rating"))
    co2 <- selectRating(input.numbers, input.width, Rating.Co2)
      .toRight(AocError.ValidationError("no CO2 scrubber rating"))
  yield binaryValue(binaryNumberBits(oxygen)) * binaryValue(binaryNumberBits(co2))
end part2

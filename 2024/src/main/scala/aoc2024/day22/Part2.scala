package aoc2024.day22

/** Number of new secret numbers each buyer generates in one day. */
private val GeneratedSecrets: Int = 2000

/** Number of consecutive price changes in the sequence the monkey watches for. */
private val SequenceLength: Int = 4

/** A price change lies in `[-9, 9]`, so each change is a base-19 digit of a sequence code. */
private val ChangeBase: Int = 19

/** Value added to a price change to turn it into a non-negative base-19 digit. */
private val ChangeOffset: Int = 9

/** Number of distinct four-change sequence codes: `19^4`. */
private val SequenceCodeCount: Int = 130321

/** Most bananas the monkey can get by selling on one price change sequence for every buyer. */
def part2(initialSecrets: Seq[Secret]): Long =
  // A local Array is the O(1)-space accumulator over the 19^4 possible change sequences.
  val totals = Array.fill(SequenceCodeCount)(0L)
  initialSecrets
    .foreach(secret => firstSalePrices(secret).foreach((code, price) => totals(code) += price))
  totals.max
end part2

/** A buyer's prices: the initial secret's price, then one price per newly generated secret. */
def prices(secret: Secret): Seq[Int] = (0 to GeneratedSecrets)
  .scanLeft(secret)((current, _) => nextSecret(current))
  .map(price => (secretValue(price) % 10).toInt)

/** Each price in `buyerPrices` after the first, minus the price immediately before it. */
def priceChanges(buyerPrices: Seq[Int]): Seq[Int] = buyerPrices.zip(buyerPrices.drop(1))
  .map((before, after) => after - before)

/** Encode consecutive price changes as an index into the totals array. */
def sequenceCode(changes: Seq[Int]): Int = changes
  .foldLeft(0)((code, change) => code * ChangeBase + (change + ChangeOffset))

/** The price each four-change sequence sells for from one buyer, counting only its first sighting.
  */
def firstSalePrices(secret: Secret): Map[Int, Int] =
  val buyerPrices = prices(secret)
  val changes = priceChanges(buyerPrices)
  // The price a window starting at change `k` sells for is the price at index `k + 4`.
  val salePrices = buyerPrices.drop(SequenceLength)
  changes.sliding(SequenceLength).zip(salePrices)
    .foldLeft(Map.empty[Int, Int]) { case (firsts, (window, price)) =>
      val code = sequenceCode(window)
      if firsts.contains(code) then firsts else firsts + (code -> price)
    }
end firstSalePrices

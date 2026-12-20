package aoc2019.day16

/** The real signal is the puzzle input repeated 10000 times.
  *
  * The first 7 digits of the initial input are the message offset.
  * Since the offset always falls in the second half of the repeated signal,
  * the pattern for every output position from the offset onward is simply
  * all 1s (all earlier positions get pattern 0), so each output digit is
  * the cumulative sum of the suffix starting at that position, mod 10.
  */
def part2(input: Input): Long =
  val offset = input.take(7).foldLeft(0): (acc, d) =>
    acc * 10 + d

  val totalLen = input.length * 10000L

  // We only need the digits from offset onward.
  // The offset falls in some repetition of the input.
  val startRep = (offset / input.length).toInt
  val startIdx = (offset % input.length).toInt
  val suffixLen = (totalLen - offset).toInt

  // Build the suffix array by collecting digits from the relevant portion
  // of the repeated signal.
  val suffix = Array.ofDim[Int](suffixLen)

  // Fill the suffix
  val _ = (0 until suffixLen).foldLeft((startRep, startIdx)): (state, pos) =>
    val (rep, idx) = state
    suffix(pos) = input(idx)
    val nextIdx = idx + 1
    if nextIdx >= input.length then (rep + 1, 0) else (rep, nextIdx)

  // Apply 100 phases: each output[i] = sum(output[i..n-1]) % 10
  for _ <- 1 to 100 do
    val _ = (suffixLen - 1 to 0 by -1).foldLeft(0): (acc, i) =>
      val newVal = (acc + suffix(i)) % 10
      suffix(i) = newVal
      newVal

  // First 8 digits form the answer
  suffix.take(8).foldLeft(0L): (acc, d) =>
    acc * 10 + d
end part2

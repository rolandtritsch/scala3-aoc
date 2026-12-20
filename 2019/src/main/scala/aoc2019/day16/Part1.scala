package aoc2019.day16

/** The base FFT pattern. */
private val basePattern: Vector[Int] = Vector(0, 1, 0, -1)

/** Compute the pattern value for output position `pos` (0-indexed) at input index `idx`. */
private def patternValue(pos: Int, idx: Int): Int =
  val rep = pos + 1
  // Skip the very first value (offset left by one)
  val fullIdx = idx + 1
  val baseIdx = (fullIdx / rep) % 4
  basePattern(baseIdx)
end patternValue

/** Apply a single FFT phase to the input signal. */
private def phase(input: Input): Input =
  input.indices.map: i =>
    val sum = input.iterator.zipWithIndex.foldLeft(0): (acc, pair) =>
      val (digit, j) = pair
      acc + digit * patternValue(i, j)
    math.abs(sum) % 10
  .toVector
end phase

/** Apply 100 FFT phases and return the first 8 digits as a concatenated integer. */
def part1(input: Input): Long =
  val result = (1 to 100).foldLeft(input): (signal, _) =>
    phase(signal)
  result.take(8).mkString.toLong
end part1
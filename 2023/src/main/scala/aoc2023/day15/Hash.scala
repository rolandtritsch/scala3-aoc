package aoc2023.day15

/** Run the HASH algorithm over text: add each ASCII code, multiply by 17, keep the value mod 256.
  */
def hash(text: String): Int = text
  .foldLeft(0)((current, char) => ((current + char.toInt) * 17) % 256)

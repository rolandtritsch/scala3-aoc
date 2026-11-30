package aoc2017.day10

def part1(input: Input): Int =
  val lengths = input.lengths.map(_.value)
  val listSize = 256
  val (finalList, _, _) = lengths.foldLeft((Array.tabulate(listSize)(identity), 0, 0)) {
    case ((list, currentPos, skipSize), length) =>
      // Reverse the sublist of given length starting at currentPos
      for i <- 0 until length / 2 do
        val idx1 = (currentPos + i) % listSize
        val idx2 = (currentPos + length - 1 - i) % listSize
        val temp = list(idx1)
        list(idx1) = list(idx2)
        list(idx2) = temp
      val newPos = (currentPos + length + skipSize) % listSize
      val newSkip = skipSize + 1
      (list, newPos, newSkip)
  }
  finalList(0) * finalList(1)

end part1

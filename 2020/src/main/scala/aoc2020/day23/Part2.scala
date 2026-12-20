package aoc2020.day23

/** Product of the labels of the two cups immediately clockwise of cup 1 after ten million moves
  * around a circle of one million cups.
  */
def part2(input: Input): Long =
  val totalCups = 1000000
  val labels = input.cups.map(cupLabel)
  // Validated input guarantees at least four labels spanning 1..n, so these accesses are safe.
  val next = circleLinks(labels, labels.max, totalCups)
  playMoves(next, labels.head, 10000000L, totalCups)
  val first = next(1)
  val second = next(first)
  first.toLong * second.toLong
end part2

/** Build the clockwise neighbour array for labels followed by increasing labels up to totalCups. */
private def circleLinks(labels: Seq[Int], maxLabel: Int, totalCups: Int): Array[Int] =
  val next = Array.ofDim[Int](totalCups + 1)
  labels.lazyZip(labels.tail).foreach { (from, to) => next(from) = to }
  val last = labels.last
  if maxLabel < totalCups then
    next(last) = maxLabel + 1
    for label <- (maxLabel + 1) until totalCups do next(label) = label + 1
    next(totalCups) = labels.head
  else next(last) = labels.head
  next
end circleLinks

/** Run the crab's moves in place on the neighbour array, advancing current clockwise each move. */
private def playMoves(next: Array[Int], start: Int, moves: Long, totalCups: Int): Unit =
  @scala.annotation.tailrec
  def loop(remainingMoves: Long, current: Int): Unit =
    if remainingMoves <= 0L then ()
    else
      val picked1 = next(current)
      val picked2 = next(picked1)
      val picked3 = next(picked2)
      val afterPicked = next(picked3)
      next(current) = afterPicked
      val destination = findPart2Destination(current, picked1, picked2, picked3, totalCups)
      val destinationNext = next(destination)
      next(destination) = picked1
      next(picked3) = destinationNext
      loop(remainingMoves - 1L, afterPicked)
  end loop
  loop(moves, start)
end playMoves

/** Search downwards from current minus one, wrapping past one and skipping the picked cups. */
private def findPart2Destination(
    current: Int,
    picked1: Int,
    picked2: Int,
    picked3: Int,
    totalCups: Int,
): Int =
  @scala.annotation.tailrec
  def search(label: Int): Int =
    val candidate = if label < 1 then totalCups else label
    if candidate == picked1 || candidate == picked2 || candidate == picked3 then
      search(candidate - 1)
    else candidate
  search(current - 1)
end findPart2Destination

package aoc2022.day20

/** One value in the circular list, tracked by its original line index. */
final case class Entry(originalIndex: Int, value: Long)
end Entry

/** Mix every entry once in original-file order, returning the circular order after mixing. */
def mix(values: Seq[Long]): Seq[Entry] =
  val initial = values.zipWithIndex.map((value, index) => Entry(index, value))
  values.indices.foldLeft(initial)(moveEntry)

private def moveEntry(entries: Seq[Entry], originalIndex: Int): Seq[Entry] =
  val current = entries.indexWhere(_.originalIndex == originalIndex)
  val entry = entries(current)
  val remaining = entries.patch(current, Nil, 1)
  val target = Math.floorMod(current.toLong + entry.value, remaining.size.toLong).toInt
  remaining.patch(target, Seq(entry), 0)
end moveEntry

/** Sum the 1000th, 2000th, and 3000th entries following zero in the circular order. */
def groveSum(entries: Seq[Entry]): Long =
  val size = entries.size
  val zeroIndex = entries.indexWhere(_.value == 0L)
  Seq(1000, 2000, 3000).map(offset => entries((zeroIndex + offset) % size).value).sum

/** Scale each value by key, then mix in place for the given rounds in original-file order. */
def mixRounds(values: Seq[Long], key: Long, rounds: Int): Seq[Entry] =
  val size = values.size
  val entries = Array.tabulate(size)(index => Entry(index, values(index) * key))
  for
    _ <- 0 until rounds
    originalIndex <- 0 until size
  do
    val current = entries.indexWhere(_.originalIndex == originalIndex)
    val entry = entries(current)
    val target = Math.floorMod(current.toLong + entry.value, (size - 1).toLong).toInt
    moveInPlace(entries, current, target)
  entries.toSeq
end mixRounds

/** Move the entry at from to to, shifting the entries between them in place. */
private def moveInPlace(entries: Array[Entry], from: Int, to: Int): Unit =
  val entry = entries(from)
  to.compare(from) match
    case -1 => Array.copy(entries, to, entries, to + 1, from - to)
    case 1  => Array.copy(entries, from + 1, entries, from, to - from)
    case _  => ()
  entries(to) = entry
end moveInPlace

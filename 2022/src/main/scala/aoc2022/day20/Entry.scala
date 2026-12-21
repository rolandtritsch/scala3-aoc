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

package aoc2021.day23

/** A packed board arrangement: three bits per cell across two 64-bit words. */
opaque type PackedState = (Long, Long)

/** The number of cells that fit in one 64-bit word at three bits per cell. */
private val cellsPerWord: Int = 21

private[day23] def packState(cells: IndexedSeq[Int]): PackedState = cells.zipWithIndex
  .foldLeft((0L, 0L)) { case ((low, high), (value, index)) =>
    if index < cellsPerWord then (low | (value.toLong << (index * 3)), high)
    else (low, high | (value.toLong << ((index - cellsPerWord) * 3)))
  }

private[day23] def cellAt(state: PackedState, index: Int): Int =
  val (low, high) = state
  if index < cellsPerWord then ((low >>> (index * 3)) & 7L).toInt
  else ((high >>> ((index - cellsPerWord) * 3)) & 7L).toInt

private[day23] def updated(state: PackedState, index: Int, value: Int): PackedState =
  val (low, high) = state
  if index < cellsPerWord then
    val shift = index * 3
    val mask = 7L << shift
    ((low & ~mask) | (value.toLong << shift), high)
  else
    val shift = (index - cellsPerWord) * 3
    val mask = 7L << shift
    (low, (high & ~mask) | (value.toLong << shift))
end updated

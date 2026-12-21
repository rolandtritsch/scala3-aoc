package aoc2021.day20

/** The 512-entry image enhancement algorithm, indexed by a 9-bit pixel window. */
final case class EnhancementTable(entries: IndexedSeq[Pixel]):
  def lookup(index: Int): Pixel = entries(index)
end EnhancementTable

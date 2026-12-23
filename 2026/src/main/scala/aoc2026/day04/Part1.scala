package aoc2026.day04

/** Total printer instructions needed to reprint every damaged barcode. */
def part1(barcodes: Seq[Barcode]): Long = barcodes.map(minimalInstructions).map(_.toLong).sum

/** Fewest instructions whose repetition matches every legible cell of one barcode. */
private def minimalInstructions(barcode: Barcode): Int =
  def search(period: Int): Int =
    if periodMatches(barcode.cells, period) then period else search(period + 1)
  search(1)

/** Whether repeating `period` instructions matches every legible cell. */
private def periodMatches(cells: Seq[Option[Color]], period: Int): Boolean =
  val known = cells.zipWithIndex.collect { case (Some(color), index) => (index % period, color) }
  known.forall { case (residue, color) => known.filter(_._1 == residue).forall(_._2 == color) }

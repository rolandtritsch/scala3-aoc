package aoc2026.day04

/** Fewest printer instructions to reprint the document read as one giant barcode.
  *
  * The newlines were noise: removing them joins every line's cells end to end into a single
  * barcode, so the answer is that one barcode's minimum, not the sum of each line's.
  */
def part2(barcodes: Seq[Barcode]): Long = minimalInstructions(singleBarcode(barcodes)).toLong

/** One barcode whose cells are every line's cells joined end to end. */
private def singleBarcode(barcodes: Seq[Barcode]): Barcode = Barcode(barcodes.flatMap(_.cells))

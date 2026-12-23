package aoc2026.day04

/** Total printer instructions needed to reprint every damaged barcode in the list. */
def part1(barcodes: Seq[Barcode]): Long = barcodes
  .map(barcode => minimalInstructions(barcode).toLong).sum

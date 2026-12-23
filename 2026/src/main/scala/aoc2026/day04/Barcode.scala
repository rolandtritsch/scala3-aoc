package aoc2026.day04

/** One damaged barcode, where each cell is a legible color or `None` when illegible. */
final case class Barcode(cells: Seq[Option[Color]])

package aoc2026.day04

import scala.annotation.tailrec

/** Fewest printer instructions whose repetition matches every legible cell of one barcode.
  *
  * The printer repeats the instruction sequence and cuts the output off at the barcode's length, so
  * `period` instructions work exactly when every pair of legible cells whose indexes are congruent
  * modulo `period` names the same color. A period equal to the cell count always works, since each
  * cell then sits at its own residue, so searching periods upward finds the minimum.
  */
def minimalInstructions(barcode: Barcode): Int =
  @tailrec
  def search(period: Int): Int =
    if periodMatches(barcode.cells, period) then period else search(period + 1)
  search(1)

/** Whether repeating `period` instruction colors matches every legible cell. */
private def periodMatches(cells: Seq[Option[Color]], period: Int): Boolean =
  val known = cells.zipWithIndex.collect { case (Some(color), index) => (index, color) }
  @tailrec
  def check(remaining: Seq[(Int, Color)], residues: Map[Int, Color]): Boolean = remaining match
    case Seq()                  => true
    case (index, color) +: rest => residues.get(index % period) match
        case Some(existing) if existing != color => false
        case Some(_)                             => check(rest, residues)
        case None => check(rest, residues.updated(index % period, color))
  end check
  check(known, Map.empty)
end periodMatches

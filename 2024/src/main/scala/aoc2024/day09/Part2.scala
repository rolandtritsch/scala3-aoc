package aoc2024.day09

import scala.annotation.tailrec

/** Whole-file compaction: move each file once, highest ID first, into the leftmost fitting span. */
def part2(disk: DiskMap): Long =
  val lengths = fileLengths(disk.segments)
  checksum(compact(disk.segments.toVector, lengths, lengths.length - 1))

/** File lengths indexed by file ID; `parse` assigns IDs in ascending disk order. */
private def fileLengths(segments: Seq[Segment]): IndexedSeq[Int] = segments
  .collect { case Segment.FileSpan(_, length) => length }.toIndexedSeq

/** Move every file from the highest ID down, relocating it once if a free span fits to its left. */
@tailrec
private def compact(
    segments: Vector[Segment],
    lengths: IndexedSeq[Int],
    fileId: Int,
): Vector[Segment] =
  if fileId < 0 then segments
  else
    val length = lengths(fileId)
    val fileIndex = segments.indexWhere(isFile(fileId))
    if fileIndex < 0 then compact(segments, lengths, fileId - 1)
    else
      firstFittingFree(segments, fileIndex, length) match
        case None                          => compact(segments, lengths, fileId - 1)
        case Some((freeIndex, freeLength)) =>
          val moved = moveFile(segments, fileId, length, fileIndex, freeIndex, freeLength)
          compact(moved, lengths, fileId - 1)
end compact

/** Whether a segment is the file with the given ID. */
private def isFile(fileId: Int)(segment: Segment): Boolean = segment match
  case Segment.FileSpan(id, _) => id == fileId
  case Segment.FreeSpan(_)     => false

/** The leftmost free span before `limit` that fits `length` blocks, as its index and span length.
  */
private def firstFittingFree(
    segments: Vector[Segment],
    limit: Int,
    length: Int,
): Option[(Int, Int)] =
  val prefix = segments.take(limit)
  val index = prefix.indexWhere {
    case Segment.FileSpan(_, _)       => false
    case Segment.FreeSpan(freeLength) => freeLength >= length
  }
  if index < 0 then None
  else prefix.lift(index).collect { case Segment.FreeSpan(freeLength) => (index, freeLength) }
end firstFittingFree

/** Relocate one file into the free span at `freeIndex` (always left of `fileIndex`), leaving free
  * space behind; adjacent free spans merge so the remaining space stays a disjoint maximum.
  */
private def moveFile(
    segments: Vector[Segment],
    fileId: Int,
    length: Int,
    fileIndex: Int,
    freeIndex: Int,
    freeLength: Int,
): Vector[Segment] =
  val vacated = segments.updated(fileIndex, Segment.FreeSpan(length))
  val remainder = freeLength - length
  val entries =
    if remainder > 0 then Seq(Segment.FileSpan(fileId, length), Segment.FreeSpan(remainder))
    else Seq(Segment.FileSpan(fileId, length))
  val placed = vacated.patch(freeIndex, entries, 1)
  // Inserting at `freeIndex`, before `fileIndex`, shifts the vacated span right by the net insertion.
  mergeAroundFree(placed, fileIndex + entries.length - 1)
end moveFile

/** Merge the free span at `index` with any free neighbours so free spans stay disjoint maxima. */
private def mergeAroundFree(segments: Vector[Segment], index: Int): Vector[Segment] = segments
  .lift(index) match
  case Some(Segment.FreeSpan(length)) => (segments.lift(index - 1), segments.lift(index + 1)) match
      case (Some(Segment.FreeSpan(left)), Some(Segment.FreeSpan(right))) => segments
          .patch(index - 1, Seq(Segment.FreeSpan(left + length + right)), 3)
      case (Some(Segment.FreeSpan(left)), _) => segments
          .patch(index - 1, Seq(Segment.FreeSpan(left + length)), 2)
      case (_, Some(Segment.FreeSpan(right))) => segments
          .patch(index, Seq(Segment.FreeSpan(length + right)), 2)
      case _ => segments
  case _ => segments
end mergeAroundFree

/** Sum position times file ID over every occupied block of the compacted disk. */
private def checksum(segments: Seq[Segment]): Long =
  val (_, total) = segments.foldLeft((0L, 0L)) { case ((position, total), segment) =>
    segment match
      case Segment.FileSpan(id, length) =>
        val blockPositions = length.toLong * position + length.toLong * (length.toLong - 1) / 2
        (position + length, total + id.toLong * blockPositions)
      case Segment.FreeSpan(length) => (position + length, total)
  }
  total
end checksum

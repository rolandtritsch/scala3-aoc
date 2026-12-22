package aoc2024.day09

import scala.annotation.tailrec

/** Compact individual file blocks from the end of the disk into the leftmost free space. */
def part1(disk: DiskMap): Long =
  val blocks = expand(disk).toList
  val fileCount = blocks.count(_.isDefined)
  compactChecksum(blocks.take(fileCount), blocks.flatten.reverse, 0, 0L)

/** Expand dense spans into one optional file ID per disk block. */
private def expand(disk: DiskMap): Seq[Option[Int]] = disk.segments.flatMap {
  case Segment.FileSpan(id, length) => Seq.fill(length)(Some(id))
  case Segment.FreeSpan(length)     => Seq.fill(length)(None)
}

/** Checksum the compacted prefix, pulling replacements from the reversed file blocks in order.
  *
  * The compacted disk's first `fileCount` positions are the original prefix, with every free slot
  * filled by the next file block taken from the end of the original disk. Once the prefix is
  * exhausted, all file blocks have been placed and the remainder is trailing free space.
  */
@tailrec
private def compactChecksum(
    prefix: List[Option[Int]],
    fromEnd: List[Int],
    position: Int,
    total: Long,
): Long = (prefix, fromEnd) match
  case (Nil, _)              => total
  case (Some(id) :: rest, _) =>
    compactChecksum(rest, fromEnd, position + 1, total + position.toLong * id.toLong)
  case (None :: rest, id :: ids) =>
    compactChecksum(rest, ids, position + 1, total + position.toLong * id.toLong)
  case (None :: _, Nil) => total
end compactChecksum

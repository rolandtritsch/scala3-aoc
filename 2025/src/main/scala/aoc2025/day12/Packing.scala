package aoc2025.day12

import scala.annotation.tailrec
import scala.collection.immutable.BitSet

/** Whether a region's grid can hold every present it demands, rotated or flipped as needed.
  *
  * Presents are placed one at a time, largest first, at the first grid position and footprint that
  * keeps them clear of the presents already placed; a placement that leaves the remaining presents
  * too little room makes the search backtrack. The search is exhaustive, so `true` is always backed
  * by a layout and `false` by the absence of one; the cell-count bound rejects regions that are too
  * small before any placement is tried.
  */
def fits(region: Region): Boolean =
  val presents = presentsOf(region.demands).sortBy(present => -present.area)
  val freeCells = region.width * region.height
  if presents.foldLeft(0)((total, present) => total + present.area) > freeCells then false
  else place(region.width, region.height, presents, suffixAreas(presents), 0, BitSet.empty, 0)

/** Expand a region's per-shape counts into its individual presents. */
private def presentsOf(demands: Seq[Demand]): Vector[Present] = demands.flatMap { demand =>
  val present = Present(demand.shape.id, orientations(demand.shape), shapeArea(demand.shape))
  Seq.fill(demand.count)(present)
}.toVector

/** Total present area from each index on, so an index's remaining area costs O(1) to read. */
private def suffixAreas(presents: Vector[Present]): Vector[Int] = presents.reverse
  .scanLeft(0)((total, present) => total + present.area).reverse

/** Whether the presents from `index` on can be placed on the grid's remaining free cells.
  *
  * `minOrdinal` is the lowest placement ordinal allowed for this present: identical presents are
  * placed at non-decreasing ordinals, so permutations of identical presents are searched once.
  */
private def place(
    width: Int,
    height: Int,
    presents: Vector[Present],
    suffixAreas: Vector[Int],
    index: Int,
    occupied: BitSet,
    minOrdinal: Int,
): Boolean =
  if index == presents.length then true
  else if suffixAreas(index) > width * height - occupied.size then false
  else
    val present = presents(index)
    val firstOrdinal =
      if index > 0 && presents(index - 1).shapeId == present.shapeId then minOrdinal else 0
    placeFrom(width, height, presents, suffixAreas, index, occupied, firstOrdinal)
end place

/** Try the present's placements from `ordinal` on, recursing into the remaining presents.
  *
  * A placement ordinal counts grid positions in row-major order, and within a position the
  * present's footprints in order, so walking ordinals visits every placement exactly once.
  */
@tailrec
private def placeFrom(
    width: Int,
    height: Int,
    presents: Vector[Present],
    suffixAreas: Vector[Int],
    index: Int,
    occupied: BitSet,
    ordinal: Int,
): Boolean =
  val present = presents(index)
  val footprintCount = present.footprints.length
  val position = ordinal / footprintCount
  val footprint = present.footprints(ordinal % footprintCount)
  if position >= width * height then false
  else if fitsAt(width, height, position, footprint, occupied) then
    val nextIndex = index + 1
    val nextMin =
      if nextIndex < presents.length && presents(nextIndex).shapeId == present.shapeId then ordinal
      else 0
    if place(
        width,
        height,
        presents,
        suffixAreas,
        nextIndex,
        occupy(width, position, footprint, occupied),
        nextMin,
      )
    then true
    else placeFrom(width, height, presents, suffixAreas, index, occupied, ordinal + 1)
  else placeFrom(width, height, presents, suffixAreas, index, occupied, ordinal + 1)
end placeFrom

/** Whether the footprint anchored at the grid position stays on the grid and off occupied cells.
  */
private def fitsAt(
    width: Int,
    height: Int,
    position: Int,
    footprint: Seq[Cell],
    occupied: BitSet,
): Boolean =
  val originX = position % width
  val originY = position / width
  footprint.forall { cell =>
    val x = originX + cell.x
    val y = originY + cell.y
    x < width && y < height && !occupied.contains(y * width + x)
  }
end fitsAt

/** Mark the footprint's cells as occupied, anchored at the grid position. */
private def occupy(width: Int, position: Int, footprint: Seq[Cell], occupied: BitSet): BitSet =
  val originX = position % width
  val originY = position / width
  footprint
    .foldLeft(occupied)((bits, cell) => bits + ((originY + cell.y) * width + originX + cell.x))

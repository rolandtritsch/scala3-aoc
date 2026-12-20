package aoc2020.day20

/** Number of '#' cells not covered by a sea monster after assembling the tiles and stripping their
  * borders; `None` when no complete arrangement or sea monster exists.
  */
def part2(input: Input): Option[Int] = assemble(input).flatMap { placed =>
  val image = assembleImage(placed, gridSize(input))
  seaMonsterRoughness(image)
}

/** Column offsets of each row of the sea monster's '#' cells. */
private val seaMonsterRows: Seq[Seq[Int]] =
  Seq(Seq(18), Seq(0, 5, 6, 11, 12, 17, 18, 19), Seq(1, 4, 7, 10, 13, 16))

private val seaMonsterWidth: Int = 20

private def gridSize(input: Input): Int =
  @scala.annotation.tailrec
  def loop(size: Int): Int = if size * size >= input.tiles.length then size else loop(size + 1)
  loop(1)

private def assemble(input: Input): Option[Seq[Variant]] =
  val size = gridSize(input)
  val variants = input.tiles.flatMap(variantsFor)
  val index = indexVariants(variants)
  placeTile(0, Seq.empty, Set.empty, size, variants, index)

private def placeTile(
    position: Int,
    placed: Seq[Variant],
    used: Set[TileId],
    size: Int,
    variants: Seq[Variant],
    index: VariantIndex,
): Option[Seq[Variant]] =
  if position == size * size then Some(placed)
  else
    val candidates = candidatesAt(position, placed, size, variants, index)
      .filterNot(candidate => used.contains(candidate.id))
    tryCandidates(candidates, position, placed, used, size, variants, index)
end placeTile

private def candidatesAt(
    position: Int,
    placed: Seq[Variant],
    size: Int,
    variants: Seq[Variant],
    index: VariantIndex,
): Seq[Variant] =
  val row = position / size
  val col = position % size
  if row == 0 && col == 0 then variants
  else if row == 0 then index.byLeft.getOrElse(placed(position - 1).borders.right, Seq.empty)
  else if col == 0 then index.byTop.getOrElse(placed(position - size).borders.bottom, Seq.empty)
  else
    index.byTopLeft.getOrElse(
      (placed(position - size).borders.bottom, placed(position - 1).borders.right),
      Seq.empty,
    )
end candidatesAt

private def tryCandidates(
    candidates: Seq[Variant],
    position: Int,
    placed: Seq[Variant],
    used: Set[TileId],
    size: Int,
    variants: Seq[Variant],
    index: VariantIndex,
): Option[Seq[Variant]] = candidates match
  case Seq()             => None
  case candidate +: rest =>
    placeTile(position + 1, placed :+ candidate, used + candidate.id, size, variants, index)
      .orElse(tryCandidates(rest, position, placed, used, size, variants, index))
end tryCandidates

private def indexVariants(variants: Seq[Variant]): VariantIndex = VariantIndex(
  byTop = variants.groupBy(_.borders.top),
  byLeft = variants.groupBy(_.borders.left),
  byTopLeft = variants.groupBy(variant => (variant.borders.top, variant.borders.left)),
)

private def variantsFor(tile: Tile): Seq[Variant] = Orientation.values.toSeq
  .map(orientation => orientRows(tile.rows, orientation)).distinct
  .map(rows => Variant(tile.id, rows, bordersOf(rows)))

private def bordersOf(rows: Seq[String]): Borders = Borders(
  top = edge(rows.head),
  bottom = edge(rows.last),
  left = edge(rows.map(_.head).mkString),
  right = edge(rows.map(_.last).mkString),
)
end bordersOf

private def orientationParts(orientation: Orientation): (Boolean, Int) = orientation match
  case Orientation.Identity                  => (false, 0)
  case Orientation.Rotate90                  => (false, 1)
  case Orientation.Rotate180                 => (false, 2)
  case Orientation.Rotate270                 => (false, 3)
  case Orientation.MirrorHorizontal          => (true, 0)
  case Orientation.MirrorHorizontalRotate90  => (true, 1)
  case Orientation.MirrorHorizontalRotate180 => (true, 2)
  case Orientation.MirrorHorizontalRotate270 => (true, 3)
end orientationParts

private def orientRows(rows: Seq[String], orientation: Orientation): Seq[String] =
  val (mirrored, quarterTurns) = orientationParts(orientation)
  val base = if mirrored then rows.map(_.reverse) else rows
  rotateClockwise(base, quarterTurns)

private def rotateClockwise(rows: Seq[String], quarterTurns: Int): Seq[String] =
  @scala.annotation.tailrec
  def loop(current: Seq[String], remaining: Int): Seq[String] =
    if remaining == 0 then current else loop(rotateClockwiseOnce(current), remaining - 1)
  loop(rows, quarterTurns)

private def rotateClockwiseOnce(rows: Seq[String]): Seq[String] = transposeRows(rows).map(_.reverse)

private def transposeRows(rows: Seq[String]): Seq[String] = rows.indices
  .map(col => rows.map(_.charAt(col)).mkString)

private def assembleImage(placed: Seq[Variant], size: Int): Seq[String] = placed.grouped(size).toSeq
  .flatMap(rowOfTiles => rowOfTiles.map(innerRows).transpose.map(_.mkString))

private def innerRows(variant: Variant): Seq[String] = variant.rows.tail.dropRight(1)
  .map(_.drop(1).dropRight(1))

private def seaMonsterRoughness(image: Seq[String]): Option[Int] = Orientation.values.toSeq
  .map(orientation => orientRows(image, orientation)).flatMap(roughnessInOrientation).headOption

private def roughnessInOrientation(image: Seq[String]): Option[Int] =
  val origins = seaMonsterOrigins(image)
  if origins.isEmpty then None
  else
    val covered = coveredCellCount(origins)
    Some(image.map(_.count(_ == '#')).sum - covered)
end roughnessInOrientation

private def coveredCellCount(origins: Seq[(Int, Int)]): Int = origins.flatMap { case (top, left) =>
  seaMonsterRows.zipWithIndex.flatMap { case (columns, rowOffset) =>
    columns.map(colOffset => (top + rowOffset, left + colOffset))
  }
}.toSet.size

private def seaMonsterOrigins(image: Seq[String]): Seq[(Int, Int)] =
  val height = seaMonsterRows.length
  val imageWidth = image.map(_.length).minOption.getOrElse(0)
  if image.length < height || imageWidth < seaMonsterWidth then Seq.empty
  else
    for
      top <- 0 to image.length - height
      left <- 0 to imageWidth - seaMonsterWidth if seaMonsterFits(image, top, left)
    yield (top, left)
end seaMonsterOrigins

private def seaMonsterFits(image: Seq[String], top: Int, left: Int): Boolean = seaMonsterRows
  .zipWithIndex.forall { case (columns, rowOffset) =>
    val row = image(top + rowOffset)
    columns.forall(colOffset => row.charAt(left + colOffset) == '#')
  }

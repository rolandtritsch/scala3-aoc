package aoc2022.day22

import scala.annotation.tailrec

import aoc2022.util.AocError

/** A validated fold of the flat map's six face blocks into a cube. */
final case class Cube(
    faceSize: Int,
    faces: Map[Block, CubeFace],
    blockByNormal: Map[CubeVector, Block],
)
end Cube

/** Fold the valid board tiles into a cube and check that they form six square faces. */
def parseCube(filename: String, board: Board): Either[AocError, Cube] =
  for
    size <- faceSize(filename, board.tiles.size)
    blocks <- faceBlocks(filename, board.tiles.keySet, size)
    faces <- orientFaces(filename, blocks)
  yield Cube(size, faces, faces.toSeq.map { case (block, face) => face.normal -> block }.toMap)
end parseCube

private def faceSize(filename: String, tileCount: Int): Either[AocError, Int] =
  if tileCount % 6 != 0 then
    Left(AocError.ParseError(filename, "board tiles must form six equal square faces"))
  else
    val perFace = tileCount / 6
    val size = math.sqrt(perFace.toDouble).round.toInt
    if size > 0 && size * size == perFace then Right(size)
    else Left(AocError.ParseError(filename, "board tiles must form six square faces"))
end faceSize

private def faceBlocks(
    filename: String,
    positions: Set[Position],
    size: Int,
): Either[AocError, Set[Block]] =
  val grouped = positions
    .groupMap(position => Block(position.row / size, position.column / size))(identity)
  if grouped.size != 6 then
    Left(AocError.ParseError(filename, s"expected 6 face blocks, found ${grouped.size}"))
  else if grouped.values.exists(_.size != size * size) then
    Left(AocError.ParseError(filename, "each face block must be a full square"))
  else Right(grouped.keySet)
end faceBlocks

private def orientFaces(
    filename: String,
    blocks: Set[Block],
): Either[AocError, Map[Block, CubeFace]] = blocks
  .minByOption(block => (block.row, block.column)) match
  case None        => Left(AocError.ParseError(filename, "board has no face blocks"))
  case Some(start) =>
    val base = CubeFace(CubeVector.PosX, CubeVector.PosY, CubeVector.PosZ)
    for
      faces <- assignOrientations(filename, blocks, Seq(start), Map(start -> base))
      _ <- validateOrientations(filename, blocks, faces)
    yield faces
end orientFaces

private def validateOrientations(
    filename: String,
    blocks: Set[Block],
    faces: Map[Block, CubeFace],
): Either[AocError, Unit] =
  if faces.size != blocks.size then
    Left(AocError.ParseError(filename, "face blocks do not form one connected cube net"))
  else if faces.values.map(_.normal).toSet.size != 6 then
    Left(AocError.ParseError(filename, "face blocks do not fold to six distinct cube faces"))
  else if !faces.values.forall(face => cross(face.right, face.down).contains(face.normal)) then
    Left(AocError.ParseError(filename, "face block orientations are inconsistent"))
  else Right(())
end validateOrientations

@tailrec
private def assignOrientations(
    filename: String,
    blocks: Set[Block],
    pending: Seq[Block],
    faces: Map[Block, CubeFace],
): Either[AocError, Map[Block, CubeFace]] = pending match
  case Seq()         => Right(faces)
  case block +: rest => faces.get(block) match
      case None       => Left(AocError.ParseError(filename, "face block has no orientation"))
      case Some(face) =>
        val candidates = foldedNeighbours(block, face).filter { case (neighbour, _) =>
          blocks.contains(neighbour)
        }
        val conflict = candidates.collectFirst {
          case (neighbour, nextFace) if faces.get(neighbour).exists(_ != nextFace) => neighbour
        }
        conflict match
          case Some(neighbour) => Left(AocError.ParseError(
              filename,
              s"conflicting cube fold at face block row ${neighbour.row + 1}, column ${neighbour
                  .column + 1}",
            ))
          case None =>
            val fresh = candidates.filter { case (neighbour, _) => !faces.contains(neighbour) }
            assignOrientations(filename, blocks, rest ++ fresh.map(_._1), faces ++ fresh)
end assignOrientations

private def foldedNeighbours(block: Block, face: CubeFace): Seq[(Block, CubeFace)] = Seq(
  Block(block.row, block.column + 1) -> CubeFace(negate(face.normal), face.down, face.right),
  Block(block.row, block.column - 1) -> CubeFace(face.normal, face.down, negate(face.right)),
  Block(block.row + 1, block.column) -> CubeFace(face.right, negate(face.normal), face.down),
  Block(block.row - 1, block.column) -> CubeFace(face.right, face.normal, negate(face.down)),
)
end foldedNeighbours

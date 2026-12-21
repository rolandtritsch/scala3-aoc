package aoc2022.day22

import scala.annotation.tailrec

import aoc2022.util.AocError

/** Final password after following the path on the folded cube. */
def part2(input: Input): Either[AocError, Int] = followCube(input.board, input.cube, input.path)
  .map(end => 1000 * (end.position.row + 1) + 4 * (end.position.column + 1) + end.facing.index)

private def followCube(board: Board, cube: Cube, path: Seq[Instruction]): Either[AocError, Walker] =
  path.foldLeft[Either[AocError, Walker]](Right(Walker(board.start, Facing.Right))) {
    (result, instruction) =>
      result.flatMap { walker =>
        instruction match
          case Instruction.Move(steps)     => advanceCube(board, cube, walker, steps)
          case Instruction.Turn(direction) =>
            Right(Walker(walker.position, turnFacing(walker.facing, direction)))
      }
  }
end followCube

@tailrec
private def advanceCube(
    board: Board,
    cube: Cube,
    walker: Walker,
    steps: Int,
): Either[AocError, Walker] =
  if steps <= 0 then Right(walker)
  else
    stepOnCube(board, cube, walker) match
      case Left(error)       => Left(error)
      case Right(None)       => Right(walker)
      case Right(Some(next)) => advanceCube(board, cube, next, steps - 1)
end advanceCube

private def stepOnCube(board: Board, cube: Cube, walker: Walker): Either[AocError, Option[Walker]] =
  val size = cube.faceSize
  val block = Block(walker.position.row / size, walker.position.column / size)
  cube.faces.get(block) match
    case None => Left(AocError.ValidationError(s"cube has no face at block ${block.row + 1}, ${block
          .column + 1}"))
    case Some(face) =>
      val localRow = walker.position.row - block.row * size
      val localColumn = walker.position.column - block.column * size
      val nextRow = localRow + walker.facing.rowDelta
      val nextColumn = localColumn + walker.facing.columnDelta
      val candidate: Either[AocError, (Position, Facing)] =
        if nextRow >= 0 && nextRow < size && nextColumn >= 0 && nextColumn < size then
          Right(
            (Position(block.row * size + nextRow, block.column * size + nextColumn), walker.facing)
          )
        else wrapAcrossEdge(cube, face, localRow, localColumn, walker.facing)
      candidate.flatMap { case (position, facing) =>
        board.tiles.get(position) match
          case Some(Tile.Open) => Right(Some(Walker(position, facing)))
          case Some(Tile.Wall) => Right(None)
          case None            => Left(AocError.ValidationError("cube wrap left the board"))
      }
end stepOnCube

private def wrapAcrossEdge(
    cube: Cube,
    face: CubeFace,
    localRow: Int,
    localColumn: Int,
    facing: Facing,
): Either[AocError, (Position, Facing)] =
  val size = cube.faceSize
  val heading = facingVector(face, facing)
  val edgeDirection = facing match
    case Facing.Right | Facing.Left => face.down
    case Facing.Down | Facing.Up    => face.right
  val edgeIndex = facing match
    case Facing.Right | Facing.Left => localRow
    case Facing.Down | Facing.Up    => localColumn
  for
    targetBlock <- cube.blockByNormal.get(heading)
      .toRight(AocError.ValidationError("cube has no face in the movement direction"))
    targetFace <- cube.faces.get(targetBlock)
      .toRight(AocError.ValidationError("cube target face is missing"))
    edge <- entryEdge(face.normal, targetFace)
    mappedIndex <- mappedEdgeIndex(edgeIndex, size, edgeDirection, edgeAxis(targetFace, edge))
    nextFacing <- facingForHeading(targetFace, negate(face.normal))
  yield
    val (targetRow, targetColumn) = edgeLocalPosition(edge, mappedIndex, size)
    val position =
      Position(targetBlock.row * size + targetRow, targetBlock.column * size + targetColumn)
    (position, nextFacing)
end wrapAcrossEdge

private def facingVector(face: CubeFace, facing: Facing): CubeVector = facing match
  case Facing.Right => face.right
  case Facing.Left  => negate(face.right)
  case Facing.Down  => face.down
  case Facing.Up    => negate(face.down)

/** The edge of `targetFace` lying toward the current face's outward normal. */
private def entryEdge(faceNormal: CubeVector, targetFace: CubeFace): Either[AocError, EntryEdge] =
  if faceNormal == targetFace.right then Right(EntryEdge.Right)
  else if faceNormal == negate(targetFace.right) then Right(EntryEdge.Left)
  else if faceNormal == targetFace.down then Right(EntryEdge.Bottom)
  else if faceNormal == negate(targetFace.down) then Right(EntryEdge.Top)
  else Left(AocError.ValidationError("cube edge orientation is inconsistent"))
end entryEdge

private def edgeAxis(targetFace: CubeFace, edge: EntryEdge): CubeVector = edge match
  case EntryEdge.Top | EntryEdge.Bottom => targetFace.right
  case EntryEdge.Left | EntryEdge.Right => targetFace.down

private def mappedEdgeIndex(
    index: Int,
    size: Int,
    currentDirection: CubeVector,
    targetDirection: CubeVector,
): Either[AocError, Int] =
  if currentDirection == targetDirection then Right(index)
  else if currentDirection == negate(targetDirection) then Right(size - 1 - index)
  else Left(AocError.ValidationError("cube edge axes do not align"))
end mappedEdgeIndex

private def edgeLocalPosition(edge: EntryEdge, index: Int, size: Int): (Int, Int) = edge match
  case EntryEdge.Top    => (0, index)
  case EntryEdge.Bottom => (size - 1, index)
  case EntryEdge.Left   => (index, 0)
  case EntryEdge.Right  => (index, size - 1)

private def facingForHeading(targetFace: CubeFace, heading: CubeVector): Either[AocError, Facing] =
  if heading == targetFace.right then Right(Facing.Right)
  else if heading == negate(targetFace.right) then Right(Facing.Left)
  else if heading == targetFace.down then Right(Facing.Down)
  else if heading == negate(targetFace.down) then Right(Facing.Up)
  else Left(AocError.ValidationError("cube heading does not align with target face"))
end facingForHeading

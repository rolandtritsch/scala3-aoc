package aoc2020.day20

import aoc2020.util.AocError

/** Parse blank-line separated tile blocks and validate the whole collection. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val blocks = groupBlocks(input.linesIterator.zipWithIndex)
  for
    tiles <- parseBlocks(filename, blocks)
    validated <- validateTiles(filename, tiles)
  yield validated
end parse

private def groupBlocks(lines: Iterator[(String, Int)]): Seq[Block] =
  val (blocks, current) = lines
    .foldLeft((Seq.empty[Block], Option.empty[Block])) { case ((blocks, block), (rawLine, index)) =>
      val line = rawLine.trim
      if line.isEmpty then
        block match
          case Some(currentBlock) => (blocks :+ currentBlock, None)
          case None               => (blocks, None)
      else
        block match
          case Some(currentBlock) =>
            (blocks, Some(currentBlock.copy(lines = currentBlock.lines :+ line)))
          case None => (blocks, Some(Block(index + 1, Seq(line))))
    }
  current match
    case Some(block) => blocks :+ block
    case None        => blocks
end groupBlocks

private def parseBlocks(filename: String, blocks: Seq[Block]): Either[AocError, Seq[Tile]] = blocks
  .foldLeft[Either[AocError, Seq[Tile]]](Right(Seq.empty)) { (result, block) =>
    for
      tiles <- result
      tile <- parseBlock(filename, block)
    yield tiles :+ tile
  }
end parseBlocks

private def parseBlock(filename: String, block: Block): Either[AocError, Tile] =
  val header = block.lines.head
  if !header.startsWith("Tile ") || !header.endsWith(":") then
    Left(
      AocError
        .ParseError(filename, s"line ${block.startLine}: expected \"Tile <id>:\", got \"$header\"")
    )
  else
    val idText = header.substring("Tile ".length, header.length - 1).trim
    idText.toIntOption.filter(_ >= 0) match
      case None =>
        Left(AocError.ParseError(filename, s"line ${block.startLine}: invalid tile id \"$idText\""))
      case Some(id) =>
        val rows = block.lines.tail
        if rows.length < 2 then
          Left(
            AocError
              .ParseError(filename, s"line ${block.startLine}: tile $id needs at least a 2x2 grid")
          )
        else if rows.exists(_.length != rows.length) then
          Left(
            AocError.ParseError(filename, s"line ${block.startLine}: tile $id is not a square grid")
          )
        else if rows.exists(row => !row.forall(isGridCell)) then
          Left(AocError.ParseError(
            filename,
            s"line ${block.startLine}: tile $id contains a character other than '#' or '.'",
          ))
        else Right(Tile(tileId(id), rows))
end parseBlock

private def isGridCell(cell: Char): Boolean = cell == '#' || cell == '.'

private def validateTiles(filename: String, tiles: Seq[Tile]): Either[AocError, Input] =
  if tiles.isEmpty then Left(AocError.ParseError(filename, "expected at least one tile"))
  else
    val ids = tiles.map(_.id)
    if ids.distinct.length != ids.length then
      Left(AocError.ParseError(filename, "duplicate tile id"))
    else if tiles.distinctBy(_.rows.length).length > 1 then
      Left(AocError.ParseError(filename, "all tiles must have the same size"))
    else if !isSquareNumber(tiles.length) then
      Left(
        AocError.ParseError(filename, s"tile count ${tiles.length} does not form a square image")
      )
    else Right(Input(tiles))
end validateTiles

private def isSquareNumber(count: Int): Boolean =
  @scala.annotation.tailrec
  def loop(root: Int): Boolean =
    if root * root >= count then root * root == count else loop(root + 1)
  loop(1)

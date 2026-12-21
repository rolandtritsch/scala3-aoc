package aoc2023.day02

import aoc2023.util.AocError

/** Parse every game, validating sequential numbering, reveals, and cube entries. */
def parse(filename: String, input: String): Either[AocError, Seq[Game]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one game"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Game]]](Right(Seq.empty)) { (acc, entry) =>
      val (line, index) = entry
      for
        games <- acc
        game <- parseLine(filename, line, index + 1)
      yield games :+ game
    }
end parse

/** Parse one `Game N: ...` line and validate its game number. */
private def parseLine(filename: String, line: String, expectedId: Int): Either[AocError, Game] =
  val colonIndex = line.indexOf(':')
  if colonIndex < 0 then Left(AocError.ParseError(filename, s"game $expectedId is missing ':'"))
  else
    val header = line.substring(0, colonIndex).trim
    val rest = line.substring(colonIndex + 1)
    for
      id <- parseGameId(filename, header, expectedId)
      reveals <- parseReveals(filename, id, rest)
    yield Game(id, reveals)
end parseLine

/** Parse the `Game N` header, requiring the expected sequential game number. */
private def parseGameId(filename: String, header: String, expectedId: Int): Either[AocError, Int] =
  header.split("\\s+").toSeq match
    case Seq("Game", number) => number.toIntOption match
        case Some(id) if id == expectedId => Right(id)
        case Some(id)                     =>
          Left(AocError.ParseError(filename, s"expected Game $expectedId, found Game $id"))
        case None => Left(AocError.ParseError(filename, s"invalid game number: $number"))
    case _ => Left(AocError.ParseError(filename, s"invalid game header: $header"))
end parseGameId

/** Parse the semicolon-separated reveals of a single game. */
private def parseReveals(
    filename: String,
    gameId: Int,
    text: String,
): Either[AocError, Seq[Reveal]] = text.split(";", -1).toSeq
  .foldLeft[Either[AocError, Seq[Reveal]]](Right(Seq.empty)) { (acc, part) =>
    for
      reveals <- acc
      reveal <- parseReveal(filename, gameId, part)
    yield reveals :+ reveal
  }
end parseReveals

/** Parse one comma-separated handful, rejecting duplicate or unknown colors. */
private def parseReveal(filename: String, gameId: Int, text: String): Either[AocError, Reveal] =
  val entries = text.split(",", -1).toSeq.map(_.trim)
  if entries.forall(_.isEmpty) then
    Left(AocError.ParseError(filename, s"game $gameId has an empty reveal"))
  else
    entries.foldLeft[Either[AocError, Map[CubeColor, Int]]](Right(Map.empty)) { (acc, entry) =>
      for
        counts <- acc
        pair <- parseEntry(filename, gameId, entry)
        color = pair._1
        count = pair._2
        _ <- counts.get(color) match
          case Some(_) => Left(AocError.ParseError(filename, s"game $gameId repeats $color"))
          case None    => Right(())
      yield counts.updated(color, count)
    }.map(counts =>
      Reveal(
        counts.getOrElse(CubeColor.Red, 0),
        counts.getOrElse(CubeColor.Green, 0),
        counts.getOrElse(CubeColor.Blue, 0),
      )
    )
end parseReveal

/** Parse one `<count> <color>` entry into a color and non-negative count. */
private def parseEntry(
    filename: String,
    gameId: Int,
    entry: String,
): Either[AocError, (CubeColor, Int)] = entry.split("\\s+").toSeq match
  case Seq(number, colorName) =>
    for
      count <- number.toIntOption match
        case Some(value) if value >= 0 => Right(value)
        case _                         =>
          Left(AocError.ParseError(filename, s"game $gameId has invalid cube count: $number"))
      color <- colorName match
        case "red"   => Right(CubeColor.Red)
        case "green" => Right(CubeColor.Green)
        case "blue"  => Right(CubeColor.Blue)
        case other   =>
          Left(AocError.ParseError(filename, s"game $gameId has unknown cube color: $other"))
    yield (color, count)
  case _ => Left(AocError.ParseError(filename, s"game $gameId has invalid cube entry: $entry"))
end parseEntry

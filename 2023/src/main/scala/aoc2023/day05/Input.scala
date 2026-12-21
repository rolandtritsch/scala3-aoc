package aoc2023.day05

import aoc2023.util.AocError

/** Parse the seed list and the seven category maps, validating the full conversion chain. */
def parse(filename: String, input: String): Either[AocError, Almanac] = toBlocks(input) match
  case seedsBlock +: mapBlocks =>
    for
      seeds <- parseSeeds(filename, seedsBlock)
      maps <- parseMaps(filename, mapBlocks)
      _ <- validateChain(filename, maps)
    yield Almanac(seeds, maps)
  case _ => Left(AocError.ParseError(filename, "expected a seeds line followed by maps"))
end parse

/** Split trimmed input lines into blocks separated by blank lines. */
private def toBlocks(input: String): Seq[Seq[String]] =
  val (current, blocks) = input.linesIterator.map(_.trim)
    .foldLeft((Seq.empty[String], Seq.empty[Seq[String]])) { (state, line) =>
      val (current, blocks) = state
      if line.isEmpty then (Seq.empty, if current.isEmpty then blocks else blocks :+ current)
      else (current :+ line, blocks)
    }
  if current.isEmpty then blocks else blocks :+ current
end toBlocks

/** Parse the single `seeds: ...` line into non-negative seed numbers. */
private def parseSeeds(filename: String, block: Seq[String]): Either[AocError, Seq[Long]] =
  block match
    case Seq(line) if line.startsWith("seeds:") =>
      parseNumbers(filename, "seeds", line.drop("seeds:".length))
    case Seq(_) =>
      Left(AocError.ParseError(filename, "expected the almanac to start with 'seeds:'"))
    case _ => Left(AocError.ParseError(filename, "expected a single seeds line"))
end parseSeeds

/** Parse a whitespace-separated list of non-negative numbers. */
private def parseNumbers(
    filename: String,
    label: String,
    text: String,
): Either[AocError, Seq[Long]] =
  val tokens = text.trim.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then Left(AocError.ParseError(filename, s"$label expected at least one number"))
  else
    tokens.foldLeft[Either[AocError, Seq[Long]]](Right(Seq.empty)) { (acc, token) =>
      for
        values <- acc
        value <- token.toLongOption match
          case Some(number) if number >= 0 => Right(number)
          case _ => Left(AocError.ParseError(filename, s"$label has an invalid number: $token"))
      yield values :+ value
    }
end parseNumbers

/** Parse every map block in order. */
private def parseMaps(
    filename: String,
    blocks: Seq[Seq[String]],
): Either[AocError, Seq[CategoryMap]] = blocks.zipWithIndex
  .foldLeft[Either[AocError, Seq[CategoryMap]]](Right(Seq.empty)) { (acc, entry) =>
    val (block, index) = entry
    for
      maps <- acc
      categoryMap <- parseMap(filename, block, index + 1)
    yield maps :+ categoryMap
  }
end parseMaps

/** Parse one map block: its header and range lines. */
private def parseMap(
    filename: String,
    block: Seq[String],
    mapNumber: Int,
): Either[AocError, CategoryMap] = block match
  case header +: rangeLines =>
    for
      (from, to) <- parseHeader(filename, header, mapNumber)
      ranges <- parseRanges(filename, rangeLines, mapNumber)
      _ <- validateRanges(filename, ranges, mapNumber)
    yield CategoryMap(from, to, ranges)
  case _ => Left(AocError.ParseError(filename, s"map $mapNumber is empty"))
end parseMap

/** Parse a `<from>-to-<to> map:` header into its source and destination categories. */
private def parseHeader(
    filename: String,
    header: String,
    mapNumber: Int,
): Either[AocError, (Category, Category)] =
  if !header.endsWith(" map:") then
    Left(AocError.ParseError(filename, s"map $mapNumber has invalid header: $header"))
  else
    header.stripSuffix(" map:").trim.split("-to-", -1).toSeq match
      case Seq(fromName, toName) =>
        for
          from <- parseCategory(filename, fromName.trim, mapNumber)
          to <- parseCategory(filename, toName.trim, mapNumber)
        yield (from, to)
      case _ => Left(AocError.ParseError(filename, s"map $mapNumber has invalid header: $header"))
end parseHeader

/** Parse one of the eight category names appearing in map headers. */
private def parseCategory(
    filename: String,
    name: String,
    mapNumber: Int,
): Either[AocError, Category] = name match
  case "seed"        => Right(Category.Seed)
  case "soil"        => Right(Category.Soil)
  case "fertilizer"  => Right(Category.Fertilizer)
  case "water"       => Right(Category.Water)
  case "light"       => Right(Category.Light)
  case "temperature" => Right(Category.Temperature)
  case "humidity"    => Right(Category.Humidity)
  case "location"    => Right(Category.Location)
  case other => Left(AocError.ParseError(filename, s"map $mapNumber has unknown category: $other"))
end parseCategory

/** Parse all range lines of one map. */
private def parseRanges(
    filename: String,
    lines: Seq[String],
    mapNumber: Int,
): Either[AocError, Seq[MappingRange]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, s"map $mapNumber has no ranges"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[MappingRange]]](Right(Seq.empty)) {
      (acc, entry) =>
        val (line, index) = entry
        for
          ranges <- acc
          range <- parseRange(filename, line, mapNumber, index + 1)
        yield ranges :+ range
    }
end parseRanges

/** Parse one `destination source length` range line. */
private def parseRange(
    filename: String,
    line: String,
    mapNumber: Int,
    lineNumber: Int,
): Either[AocError, MappingRange] = line.split("\\s+").toSeq.filter(_.nonEmpty) match
  case Seq(destinationText, sourceText, lengthText) =>
    for
      destination <- parseNonNegative(filename, destinationText, mapNumber, lineNumber)
      source <- parseNonNegative(filename, sourceText, mapNumber, lineNumber)
      length <- parseNonNegative(filename, lengthText, mapNumber, lineNumber)
      _ <-
        if length > 0 then Right(())
        else
          Left(AocError.ParseError(filename, s"map $mapNumber range $lineNumber has zero length"))
      _ <-
        if destination <= Long.MaxValue - length && source <= Long.MaxValue - length then Right(())
        else Left(AocError.ParseError(filename, s"map $mapNumber range $lineNumber overflows"))
    yield MappingRange(destination, source, length)
  case _ =>
    Left(AocError.ParseError(filename, s"map $mapNumber range $lineNumber needs three numbers"))
end parseRange

/** Parse one non-negative Long token. */
private def parseNonNegative(
    filename: String,
    token: String,
    mapNumber: Int,
    lineNumber: Int,
): Either[AocError, Long] = token.toLongOption match
  case Some(value) if value >= 0 => Right(value)
  case _                         => Left(
      AocError.ParseError(filename, s"map $mapNumber range $lineNumber has invalid number: $token")
    )
end parseNonNegative

/** Reject a map whose source ranges overlap, since a source could then map twice. */
private def validateRanges(
    filename: String,
    ranges: Seq[MappingRange],
    mapNumber: Int,
): Either[AocError, Unit] =
  val sorted = ranges.sortBy(_.sourceStart)
  sorted.zip(sorted.drop(1))
    .find((previous, next) => previous.sourceStart + previous.length > next.sourceStart) match
    case Some((_, next)) => Left(AocError.ParseError(
        filename,
        s"map $mapNumber has overlapping source ranges at ${next.sourceStart}",
      ))
    case None => Right(())
end validateRanges

/** Require the almanac to hold the complete seed-to-location conversion chain in order. */
private def validateChain(filename: String, maps: Seq[CategoryMap]): Either[AocError, Unit] =
  val expected = Seq(
    (Category.Seed, Category.Soil),
    (Category.Soil, Category.Fertilizer),
    (Category.Fertilizer, Category.Water),
    (Category.Water, Category.Light),
    (Category.Light, Category.Temperature),
    (Category.Temperature, Category.Humidity),
    (Category.Humidity, Category.Location),
  )
  val actual = maps.map(m => (m.from, m.to))
  if actual == expected then Right(())
  else
    Left(AocError.ParseError(
      filename,
      s"expected the full seed-to-location chain, found ${actual.mkString(", ")}",
    ))
end validateChain

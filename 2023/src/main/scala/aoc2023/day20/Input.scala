package aoc2023.day20

import aoc2023.util.AocError

/** Parse and validate the module network from raw input. */
def parse(filename: String, input: String): Either[AocError, Network] =
  for
    modules <- parseModules(filename, input.linesIterator.toSeq)
    network <- buildNetwork(filename, modules)
  yield network

/** Parse every non-blank module line, rejecting duplicate module names. */
private def parseModules(filename: String, lines: Seq[String]): Either[AocError, Seq[Module]] =
  val parsed = lines.zipWithIndex
    .foldLeft[Either[AocError, Seq[Module]]](Right(Seq.empty)) { case (acc, (raw, index)) =>
      val lineNumber = index + 1
      val line = raw.trim
      if line.isEmpty then acc
      else
        for
          modules <- acc
          module <- parseLine(filename, line, lineNumber)
          _ <-
            if modules.exists(_.name == module.name) then
              Left(
                AocError.ParseError(filename, s"line $lineNumber: duplicate module ${module.name}")
              )
            else Right(())
        yield modules :+ module
    }
  parsed.flatMap { modules =>
    if modules.isEmpty then Left(AocError.ParseError(filename, "expected at least one module"))
    else Right(modules)
  }
end parseModules

/** Parse one `<type><name> -> <destinations>` line. */
private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Module] =
  val arrow = line.indexOf("->")
  if arrow < 0 then Left(AocError.ParseError(filename, s"line $lineNumber: expected '->': $line"))
  else if line.indexOf("->", arrow + 2) >= 0 then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a single '->': $line"))
  else
    val left = line.substring(0, arrow).trim
    val right = line.substring(arrow + 2).trim
    for
      declaration <- parseDeclaration(filename, left, lineNumber)
      (name, kind) = declaration
      _ <-
        if name == "broadcaster" && kind != ModuleKind.Broadcaster then
          Left(
            AocError.ParseError(filename, s"line $lineNumber: broadcaster must not have a prefix")
          )
        else Right(())
      destinations <- parseDestinations(filename, right, lineNumber)
    yield Module(name, kind, destinations)
end parseLine

/** Translate the type prefix and name into a module name and kind. */
private def parseDeclaration(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, (String, ModuleKind)] =
  if raw.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: missing module name"))
  else if raw.startsWith("%") then
    parseName(filename, raw.drop(1), lineNumber).map(name => (name, ModuleKind.FlipFlop))
  else if raw.startsWith("&") then
    parseName(filename, raw.drop(1), lineNumber).map(name => (name, ModuleKind.Conjunction))
  else if raw == "broadcaster" then Right(("broadcaster", ModuleKind.Broadcaster))
  else parseName(filename, raw, lineNumber).map(name => (name, ModuleKind.Untyped))
end parseDeclaration

/** Parse the comma-separated destination names, preserving their order. */
private def parseDestinations(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Seq[String]] =
  val tokens = raw.split(",", -1).toSeq.map(_.trim)
  if tokens.exists(_.isEmpty) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected destination names: '$raw'"))
  else
    tokens.foldLeft[Either[AocError, Seq[String]]](Right(Seq.empty)) { (acc, token) =>
      for
        destinations <- acc
        name <- parseName(filename, token, lineNumber)
        _ <-
          if destinations.contains(name) then
            Left(AocError.ParseError(filename, s"line $lineNumber: duplicate destination '$name'"))
          else Right(())
      yield destinations :+ name
    }
end parseDestinations

/** Accept a non-empty module name of letters, digits, and underscores. */
private def parseName(filename: String, raw: String, lineNumber: Int): Either[AocError, String] =
  if raw.nonEmpty && raw.forall(char => char.isLetterOrDigit || char == '_') then Right(raw)
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid module name '$raw'"))

/** Build the network, requiring a broadcaster and recording each module's input sources. */
private def buildNetwork(filename: String, modules: Seq[Module]): Either[AocError, Network] =
  val defined = modules.map(module => module.name -> module).toMap
  if !defined.get("broadcaster").exists(_.kind == ModuleKind.Broadcaster) then
    Left(AocError.ParseError(filename, "expected a broadcaster module"))
  else
    val inputs = defined.keys.map(name =>
      name -> defined.values.withFilter(_.destinations.contains(name)).map(_.name).toSet
    ).toMap
    Right(Network(defined, inputs))
end buildNetwork

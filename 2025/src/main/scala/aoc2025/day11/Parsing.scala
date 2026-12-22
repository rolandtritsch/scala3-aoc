package aoc2025.day11

import aoc2025.util.AocError

/** Parse `device: outputs` lines and validate that the wiring has no cycles. */
def parse(filename: String, input: String): Either[AocError, Wiring] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one device"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Wiring]](Right(Wiring(Map.empty))) {
      case (acc, (line, index)) => acc
          .flatMap(wiring => parseLine(filename, index + 1, line, wiring))
    }.flatMap(wiring => validateAcyclic(filename, wiring).map(_ => wiring))
end parse

/** Parse one `device: output...` line, rejecting malformed or duplicate definitions. */
private def parseLine(
    filename: String,
    lineNumber: Int,
    line: String,
    wiring: Wiring,
): Either[AocError, Wiring] = line.indexOf(':') match
  case -1 => Left(
      AocError
        .ParseError(filename, s"line $lineNumber: expected 'device: outputs', got '${line.trim}'")
    )
  case colonIndex =>
    val name = line.take(colonIndex).trim
    val outputsText = line.drop(colonIndex + 1).trim
    if name.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: missing device name"))
    else if name.exists(_.isWhitespace) then
      Left(AocError.ParseError(filename, s"line $lineNumber: invalid device name '$name'"))
    else if wiring.links.contains(Device(name)) then
      Left(AocError.ParseError(filename, s"line $lineNumber: duplicate device '$name'"))
    else if outputsText.isEmpty then
      Left(AocError.ParseError(filename, s"line $lineNumber: device '$name' has no outputs"))
    else
      val outputs = outputsText.split("\\s+").toSeq
      outputs.find(_.contains(':')) match
        case Some(token) =>
          Left(AocError.ParseError(filename, s"line $lineNumber: invalid output '$token'"))
        case None => Right(Wiring(wiring.links + (Device(name) -> outputs.map(Device(_)))))
end parseLine

/** Require the wiring graph to be acyclic so path counting always terminates. */
private def validateAcyclic(filename: String, wiring: Wiring): Either[AocError, Unit] = wiring.links
  .keys.toSeq.sortBy(_.name).foldLeft[Either[AocError, Set[Device]]](Right(Set.empty)) {
    (acc, device) => acc.flatMap(visited => visit(filename, wiring, device, Set.empty, visited))
  }.map(_ => ())

/** Depth-first search that rejects an edge back into the current recursion path. */
private def visit(
    filename: String,
    wiring: Wiring,
    device: Device,
    path: Set[Device],
    visited: Set[Device],
): Either[AocError, Set[Device]] =
  if visited.contains(device) then Right(visited)
  else if path.contains(device) then
    Left(AocError.ParseError(filename, s"wiring contains a cycle through '${device.name}'"))
  else
    val outputs = wiring.links.getOrElse(device, Seq.empty)
    outputs.foldLeft[Either[AocError, Set[Device]]](Right(visited)) { (acc, output) =>
      acc.flatMap(seen => visit(filename, wiring, output, path + device, seen))
    }.map(seen => seen + device)
end visit

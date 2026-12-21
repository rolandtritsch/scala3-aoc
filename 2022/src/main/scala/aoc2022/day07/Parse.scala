package aoc2022.day07

import aoc2022.util.AocError

/** Parse the terminal session and replay it into the filesystem it describes. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.map(_.trim).toSeq
  for
    records <- parseRecords(filename, lines)
    directories <- buildFilesystem(filename, records)
  yield Input(directories)
end parse

/** Group each command with the `ls` output printed before the next `$` line. */
private def parseRecords(filename: String, lines: Seq[String]): Either[AocError, Seq[Record]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected a terminal session"))
  else if !lines.headOption.exists(_.startsWith("$ ")) then
    Left(AocError.ParseError(filename, "line 1: output line outside an 'ls'"))
  else
    val commandLines = lines.zipWithIndex
      .collect { case (line, index) if line.startsWith("$ ") => index }
    val bounds = commandLines :+ lines.size
    bounds.zip(bounds.drop(1)).foldLeft[Either[AocError, Seq[Record]]](Right(Seq.empty)) {
      case (result, (start, end)) => lines.slice(start, end) match
          case commandLine +: output =>
            for
              records <- result
              command <- parseCommand(filename, commandLine, start + 1)
              record <- parseBlock(filename, command, output, start + 2)
            yield records :+ record
          case Seq() => Left(AocError.ParseError(filename, s"line ${start + 1}: missing command"))
    }
end parseRecords

/** Pair one command with its output; only `ls` may print output. */
private def parseBlock(
    filename: String,
    command: Command,
    output: Seq[String],
    firstOutputLine: Int,
): Either[AocError, Record] = command match
  case Command.Change(target) =>
    if output.isEmpty then Right(Record.Navigate(target))
    else Left(AocError.ParseError(filename, s"line $firstOutputLine: output line outside an 'ls'"))
  case Command.List =>
    val numbered = output.zipWithIndex.map((text, index) => (text, firstOutputLine + index))
    parseEntries(filename, numbered).map(Record.List(_))
end parseBlock

/** The single `$` command on a line; a `$` line that is neither `ls` nor `cd` is malformed. */
private def parseCommand(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Command] =
  if line == "$ ls" then Right(Command.List)
  else if line == "$ cd" then
    Left(AocError.ParseError(filename, s"line $lineNumber: 'cd' needs a target"))
  else if line.startsWith("$ cd ") then
    parseTarget(filename, line.drop(5), lineNumber).map(Command.Change(_))
  else Left(AocError.ParseError(filename, s"line $lineNumber: unknown command '$line'"))
end parseCommand

/** Map a `cd` argument to a navigation target. */
private def parseTarget(filename: String, raw: String, lineNumber: Int): Either[AocError, Target] =
  if raw == "/" then Right(Target.Root)
  else if raw == ".." then Right(Target.Parent)
  else parseDirName(filename, lineNumber, raw).map(Target.Child(_))

/** Parse every line of one `ls` listing, preserving order so errors report the first bad line. */
private def parseEntries(
    filename: String,
    output: Seq[(String, Int)],
): Either[AocError, Seq[Entry]] = output
  .foldLeft[Either[AocError, Seq[Entry]]](Right(Seq.empty)) { case (result, (line, lineNumber)) =>
    for
      entries <- result
      entry <- parseEntry(filename, line, lineNumber)
    yield entries :+ entry
  }
end parseEntries

/** Parse one listing line: `dir <name>` or `<size> <name>`. */
private def parseEntry(filename: String, line: String, lineNumber: Int): Either[AocError, Entry] =
  line.split("\\s+").toSeq match
    case Seq("dir", rawName) => parseDirName(filename, lineNumber, rawName).map(Entry.Directory(_))
    case Seq(sizeText, name) if sizeText.nonEmpty && sizeText.forall(_.isDigit) && name.nonEmpty =>
      sizeText.toLongOption.map(size => Entry.File(name, size)).toRight(
        AocError.ParseError(filename, s"line $lineNumber: file size out of range: '$sizeText'")
      )
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected 'dir <name>' or '<size> <name>': '$line'",
      ))
end parseEntry

/** Replay the session from `/`, validating every navigation and listing it performs. */
private def buildFilesystem(
    filename: String,
    records: Seq[Record],
): Either[AocError, Map[Path, Seq[Entry]]] = records match
  case Record.Navigate(Target.Root) +: rest =>
    val start = Right((rootPath, Map.empty[Path, Seq[Entry]]))
    rest.foldLeft[Either[AocError, (Path, Map[Path, Seq[Entry]])]](start)((state, record) =>
      step(filename, state, record)
    ).map((_, directories) => completeListings(directories))
  case _ => Left(AocError.ParseError(filename, "expected the session to start with 'cd /'"))
end buildFilesystem

/** Apply one command to the current directory and the listing map collected so far. */
private def step(
    filename: String,
    state: Either[AocError, (Path, Map[Path, Seq[Entry]])],
    record: Record,
): Either[AocError, (Path, Map[Path, Seq[Entry]])] = state.flatMap { case (current, listed) =>
  record match
    case Record.Navigate(Target.Root)   => Right((rootPath, listed))
    case Record.Navigate(Target.Parent) => parentPath(current).toRight(
        AocError.ParseError(filename, s"'cd ..' from ${pathText(current)} leaves the filesystem")
      ).map(parent => (parent, listed))
    case Record.Navigate(Target.Child(name)) =>
      val listedHere = listed.getOrElse(current, Seq.empty)
      val child = childPath(current, name)
      if listsDirectory(listedHere, name) then Right((child, listed))
      else
        Left(AocError.ParseError(
          filename,
          s"'cd ${dirNameValue(name)}' from ${pathText(current)} is not a listed directory",
        ))
    case Record.List(entries) =>
      if listed.contains(current) then
        Left(AocError.ParseError(filename, s"'ls' in ${pathText(current)} is repeated"))
      else
        entries.groupBy(entryName).collectFirst { case (name, same) if same.size > 1 => name } match
          case Some(name) => Left(
              AocError.ParseError(filename, s"${pathText(current)} lists '$name' more than once")
            )
          case None => Right((current, listed.updated(current, entries)))
}
end step

/** Give every subdirectory that was never listed an empty listing, so all directories are keys. */
private def completeListings(listed: Map[Path, Seq[Entry]]): Map[Path, Seq[Entry]] =
  val children = listed.toSeq.flatMap { case (path, entries) =>
    entries.collect { case Entry.Directory(name) => childPath(path, name) }
  }
  children.foldLeft(listed) { (filled, path) =>
    if filled.contains(path) then filled else filled.updated(path, Seq.empty)
  }
end completeListings

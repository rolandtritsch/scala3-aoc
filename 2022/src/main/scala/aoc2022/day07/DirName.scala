package aoc2022.day07

import aoc2022.util.AocError

/** The name of one directory inside the filesystem tree. */
opaque type DirName = String

/** The text of a directory name, for display and path comparison. */
private[day07] def dirNameValue(name: DirName): String = name

/** Parse one directory name, rejecting names the navigation syntax cannot address. */
private[day07] def parseDirName(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, DirName] =
  if raw.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a directory name"))
  else if raw == "." || raw == ".." || raw.contains("/") || raw.exists(_.isWhitespace) then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid directory name '$raw'"))
  else Right(raw)
end parseDirName

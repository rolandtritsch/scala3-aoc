package aoc2019.util

/** A typed, recoverable failure while reading or parsing a day's input. */
enum AocError:
  case FileReadError(filename: String, cause: Throwable)
  case ParseError(filename: String, message: String)
  case ValidationError(message: String)
end AocError

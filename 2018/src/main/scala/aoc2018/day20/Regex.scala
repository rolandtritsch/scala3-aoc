package aoc2018.day20

import aoc2018.util.AocError

/** A parsed route expression.
  *
  * A route is a sequence of atoms. An atom is either a single move in a compass direction or a
  * group of alternative sub-routes. A group's options are each a sequence of atoms; an empty option
  * (for example the trailing option in `(NEWS|)`) is represented by an empty sequence.
  */
enum Regex:
  case Move(direction: Direction)
  case Group(options: Seq[Seq[Regex]])
end Regex

/** Parse a route expression wrapped in `^` and `$` into a sequence of atoms. */
def parse(filename: String, input: String): Either[AocError, Seq[Regex]] =
  val trimmed = input.trim
  if trimmed.length < 2 || trimmed.head != '^' || trimmed.last != '$' then
    Left(AocError.ParseError(filename, "route must be wrapped in ^ and $"))
  else
    val body = trimmed.substring(1, trimmed.length - 1)
    parseSequence(filename, body, 0).flatMap { (atoms, index) =>
      if index == body.length then Right(atoms)
      else
        Left(
          AocError.ParseError(filename, s"unexpected character '${body(index)}' at position $index")
        )
    }
end parse

private def parseSequence(
    filename: String,
    s: String,
    index: Int,
): Either[AocError, (Seq[Regex], Int)] =
  if index >= s.length || s(index) == ')' || s(index) == '|' then Right((Seq.empty, index))
  else
    parseAtom(filename, s, index).flatMap { (atom, next) =>
      parseSequence(filename, s, next).map((rest, end) => (atom +: rest, end))
    }
end parseSequence

private def parseAtom(filename: String, s: String, index: Int): Either[AocError, (Regex, Int)] =
  s(index) match
    case 'N' => Right((Regex.Move(Direction.North), index + 1))
    case 'S' => Right((Regex.Move(Direction.South), index + 1))
    case 'E' => Right((Regex.Move(Direction.East), index + 1))
    case 'W' => Right((Regex.Move(Direction.West), index + 1))
    case '(' => parseGroup(filename, s, index + 1)
    case c   => Left(AocError.ParseError(filename, s"unexpected character '$c' at position $index"))
end parseAtom

private def parseGroup(filename: String, s: String, index: Int): Either[AocError, (Regex, Int)] =
  def parseOptions(i: Int, acc: List[Seq[Regex]]): Either[AocError, (Seq[Seq[Regex]], Int)] =
    parseSequence(filename, s, i).flatMap { (option, next) =>
      if next >= s.length then
        Left(AocError.ParseError(filename, "unterminated group: missing ')'"))
      else if s(next) == '|' then parseOptions(next + 1, option :: acc)
      else if s(next) == ')' then Right(((option :: acc).reverse, next + 1))
      else
        Left(AocError.ParseError(filename, s"unexpected character '${s(next)}' at position $next"))
    }
  end parseOptions

  parseOptions(index, Nil).map((options, next) => (Regex.Group(options), next))
end parseGroup

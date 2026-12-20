package aoc2020.day18

import aoc2020.util.AocError

/** One lexical element of a homework expression line. */
enum Token:
  case Number(value: Long)
  case Add, Multiply, Open, Close
end Token

/** Split one expression line into tokens, ignoring whitespace and rejecting unknown characters. */
private def tokenize(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Seq[Token]] =
  @scala.annotation.tailrec
  def digitsEnd(index: Int): Int =
    if index < line.length && line.charAt(index).isDigit then digitsEnd(index + 1) else index

  @scala.annotation.tailrec
  def loop(index: Int, acc: Seq[Token]): Either[AocError, Seq[Token]] =
    if index >= line.length then Right(acc)
    else
      line.charAt(index) match
        case character if character.isWhitespace => loop(index + 1, acc)
        case character if character.isDigit      =>
          val end = digitsEnd(index + 1)
          val text = line.substring(index, end)
          text.toLongOption match
            case Some(value) => loop(end, acc :+ Token.Number(value))
            case None        => Left(AocError.ParseError(
                filename,
                s"line $lineNumber: character ${index + 1}: number '$text' is out of range",
              ))
        case '+'   => loop(index + 1, acc :+ Token.Add)
        case '*'   => loop(index + 1, acc :+ Token.Multiply)
        case '('   => loop(index + 1, acc :+ Token.Open)
        case ')'   => loop(index + 1, acc :+ Token.Close)
        case other => Left(AocError.ParseError(
            filename,
            s"line $lineNumber: character ${index + 1}: unexpected '$other'",
          ))
  end loop
  loop(0, Seq.empty)
end tokenize

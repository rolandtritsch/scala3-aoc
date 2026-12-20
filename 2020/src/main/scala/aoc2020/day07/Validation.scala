package aoc2020.day07

import aoc2020.util.AocError

/** Reject duplicate rule colors and references to bag colors with no rule. */
def validate(filename: String, input: Input): Either[AocError, Input] =
  val duplicate = input.rules.groupBy(_.color)
    .collectFirst { case (color, rules) if rules.size > 1 => bagColorValue(color) }
  duplicate match
    case Some(color) =>
      Left(AocError.ValidationError(s"$filename: duplicate bag rule for \"$color\""))
    case None =>
      val defined = input.rules.map(_.color).toSet
      val referenced = input.rules.flatMap(_.contents.map(_.bag)).toSet
      referenced.diff(defined).toSeq.minByOption(bagColorValue) match
        case Some(color) =>
          Left(AocError.ValidationError(s"$filename: bag \"${bagColorValue(color)}\" has no rule"))
        case None => Right(input)
end validate

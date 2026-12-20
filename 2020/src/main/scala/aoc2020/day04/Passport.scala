package aoc2020.day04

/** A single passport as a map from recognized field to raw value. */
final case class Passport(fields: Map[PassportField, String])

/** Fields every passport must carry; `cid` is optional. */
val requiredFields: Seq[PassportField] = Seq(
  PassportField.BirthYear,
  PassportField.IssueYear,
  PassportField.ExpirationYear,
  PassportField.Height,
  PassportField.HairColor,
  PassportField.EyeColor,
  PassportField.PassportId,
)

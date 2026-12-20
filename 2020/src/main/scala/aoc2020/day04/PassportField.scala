package aoc2020.day04

/** A field key recognized in a passport batch file. */
enum PassportField(val label: String):
  case BirthYear extends PassportField("byr")
  case IssueYear extends PassportField("iyr")
  case ExpirationYear extends PassportField("eyr")
  case Height extends PassportField("hgt")
  case HairColor extends PassportField("hcl")
  case EyeColor extends PassportField("ecl")
  case PassportId extends PassportField("pid")
  case CountryId extends PassportField("cid")

/** Parse a field label into its domain value; unknown labels are rejected. */
def parseField(label: String): Option[PassportField] = PassportField.values.find(_.label == label)

package aoc2020.day04

private val eyeColors: Set[String] = Set("amb", "blu", "brn", "gry", "grn", "hzl", "oth")

/** A passport is valid for part 2 when every required field is present and valid. */
def isValidPassport(passport: Passport): Boolean = requiredFields
  .forall(field => passport.fields.get(field).exists(isValidValue(field, _)))

private def isValidValue(field: PassportField, value: String): Boolean = field match
  case PassportField.BirthYear      => isValidYear(value, 1920, 2002)
  case PassportField.IssueYear      => isValidYear(value, 2010, 2020)
  case PassportField.ExpirationYear => isValidYear(value, 2020, 2030)
  case PassportField.Height         => isValidHeight(value)
  case PassportField.HairColor      => isValidHairColor(value)
  case PassportField.EyeColor       => eyeColors.contains(value)
  case PassportField.PassportId     => isValidPassportId(value)
  case PassportField.CountryId      => true
end isValidValue

private def isValidYear(value: String, minimum: Int, maximum: Int): Boolean = value.length == 4 &&
  isAsciiDigits(value) && value.toIntOption.exists(year => year >= minimum && year <= maximum)

private def isValidHeight(value: String): Boolean =
  if value.endsWith("cm") then
    val number = value.dropRight(2)
    isAsciiDigits(number) && number.toIntOption.exists(height => height >= 150 && height <= 193)
  else if value.endsWith("in") then
    val number = value.dropRight(2)
    isAsciiDigits(number) && number.toIntOption.exists(height => height >= 59 && height <= 76)
  else false
end isValidHeight

private def isValidHairColor(value: String): Boolean = value.length == 7 && value.startsWith("#") &&
  value.drop(1).forall(isHexDigit)

private def isHexDigit(symbol: Char): Boolean =
  (symbol >= '0' && symbol <= '9') || (symbol >= 'a' && symbol <= 'f')

private def isValidPassportId(value: String): Boolean = value.length == 9 && isAsciiDigits(value)

private def isAsciiDigits(value: String): Boolean = value.nonEmpty &&
  value.forall(symbol => symbol >= '0' && symbol <= '9')

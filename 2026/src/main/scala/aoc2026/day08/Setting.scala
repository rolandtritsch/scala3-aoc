package aoc2026.day08

/** One parsed `Label: value` parameter line. */
private enum Setting:
  case SeedValue(value: Seed)
  case StartValue(value: PasswordStart)
  case LengthValue(value: PasswordLength)

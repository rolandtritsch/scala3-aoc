package aoc2026.day08

/** The parameters collected so far while reading the input. */
private final case class Fields(
    seed: Option[Seed],
    passwordStart: Option[PasswordStart],
    passwordLength: Option[PasswordLength],
)

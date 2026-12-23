package aoc2026.day08

/** The starting letters the extension algorithm grows into a longer string. */
opaque type Seed = String

/** Build a seed from an already-validated string of letters. */
private[day08] def seed(value: String): Seed = value

/** Expose the letters of a seed. */
private[day08] def seedText(value: Seed): String = value

/** 1-based position in the extended string where the password begins. */
opaque type PasswordStart = Int

/** Build a password start from an already-validated positive integer. */
private[day08] def passwordStart(value: Int): PasswordStart = value

/** Expose the numeric value of a password start. */
private[day08] def passwordStartValue(value: PasswordStart): Int = value

/** Number of letters in the password. */
opaque type PasswordLength = Int

/** Build a password length from an already-validated positive integer. */
private[day08] def passwordLength(value: Int): PasswordLength = value

/** Expose the numeric value of a password length. */
private[day08] def passwordLengthValue(value: PasswordLength): Int = value

/** The seed and the parameters selecting the password from its extension. */
final case class Puzzle(seed: Seed, passwordStart: PasswordStart, passwordLength: PasswordLength)

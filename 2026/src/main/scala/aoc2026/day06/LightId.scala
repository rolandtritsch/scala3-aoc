package aoc2026.day06

/** A light's numeric ID, as written in the instruction manual. */
opaque type LightId = Int

/** Build a light ID from an already-validated non-negative integer. */
private[day06] def lightId(value: Int): LightId = value

/** Expose the numeric value of a light ID. */
def lightIdValue(id: LightId): Int = id

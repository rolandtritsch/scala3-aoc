package aoc2021.day16

/** A packet version, a number from 0 through 7 encoded in three bits. */
opaque type Version = Int

/** The numeric value of a packet version. */
private[day16] def versionValue(version: Version): Int = version

/** Build a packet version from the three-bit numeric value read from the header. */
private[day16] def versionFromInt(value: Int): Version = value

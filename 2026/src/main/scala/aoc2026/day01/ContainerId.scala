package aoc2026.day01

/** A container label ID. The record of which ID names which part type was lost. */
opaque type ContainerId = Int

/** Build a container label ID from an already-validated non-negative integer. */
private[day01] def containerId(value: Int): ContainerId = value

/** Expose the numeric value of a container label ID. */
def containerIdValue(id: ContainerId): Int = id

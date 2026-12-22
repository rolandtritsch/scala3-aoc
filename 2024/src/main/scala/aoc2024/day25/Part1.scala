package aoc2024.day25

/** Count lock/key pairs that fit together without overlapping in any column. */
def part1(schematics: Schematics): Int = schematics.locks
  .map(lock => schematics.keys.count(key => fits(lock, key))).sum

/** Whether every column's pin and key heights fit within the five available rows. */
private def fits(lock: Schematic.Lock, key: Schematic.Key): Boolean = lock.heights.zip(key.heights)
  .forall((lockHeight, keyHeight) => lockHeight + keyHeight <= 5)

package aoc2026.day11

/** The item number of the official North Pole hard copy of pi. */
private val piItemNumber = 2026L

/** The location ID the logistics software reports for the item number of pi. */
def part1(software: Software): Long = executeSoftware(software, piItemNumber)

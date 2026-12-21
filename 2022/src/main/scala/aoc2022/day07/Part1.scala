package aoc2022.day07

/** Directories at most this large are small enough to consider removing. */
private val smallDirectoryLimit: Long = 100000L

/** Sum the total sizes of every directory no larger than the small-directory limit. */
def part1(input: Input): Long = directorySizes(input).values.filter(_ <= smallDirectoryLimit).sum

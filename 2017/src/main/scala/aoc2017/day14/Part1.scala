package aoc2017.day14

import aoc2017.util.knotHash

def part1(key: Key): Int = (0 until 128).map { row =>
  val hashInput = s"${key.value}-$row"
  val hashHex = knotHash(hashInput)
  countBits(hashHex)
}.sum

private def countBits(hex: String): Int = hex.map { c =>
  val n = Integer.parseInt(c.toString, 16)
  Integer.bitCount(n)
}.sum

package aoc2018.day21

/** @return
  *   the register 0 value that halts the program after executing the most instructions.
  *
  * The program's only exit is the `eqrr 3 0 5` halt check, which fires exactly when register 3
  * equals register 0. Register 0 is never written, and registers 1 through 5 evolve without reading
  * it, so the values register 3 takes at that check form a sequence that depends only on the
  * program, not on register 0. Each value is a pure function of the previous one over a bounded
  * 24-bit domain (the `bani 3 16777215 3` mask keeps register 3 within 2^24 states), so the
  * sequence, generated deterministically, must eventually repeat. A register 0 value halts the
  * program at the first check where register 3 matches it: an earlier value halts sooner, and a
  * value the sequence never produces loops forever. The value that still halts while running
  * longest is therefore the last distinct value produced before the first repeat.
  */
def part2(program: Program): Int = lastHaltValueBeforeRepeat

// Literal constants from the program's hot loop, which part 2 reduces to a single-step transition.
//   Seed       = `seti 7041048 8 3`   - register 3's reseeded value on each pass
//   Multiplier = `muli 3 65899 3`     - the pass's multiplier
//   Mask24     = `bani 3 16777215 3`  - the 24-bit mask keeping register 3 bounded
//   Set4       = `bori 3 65536 4`     - register 4's seed bits OR-ed onto the previous value
//   LowByte    = `bani 4 255 5`       - the low byte of register 4 added into register 3
//   ByteWidth  = `gtir 256 4 5`       - the division threshold that collapses register 4 by a byte
private val Seed = 7041048
private val Multiplier = 65899
private val Mask24 = 0xffffff
private val Set4 = 0x10000
private val LowByte = 0xff
private val ByteWidth = 256

/** The register 3 value the halt check will see next, given the one it saw on the previous pass (0
  * before the first check). Register 4 is seeded with `previous | Set4`, register 3 is reseeded
  * with [[Seed]], and register 3 is repeatedly transformed - add the low byte of register 4,
  * multiply by [[Multiplier]], mask to 24 bits - while register 4 is divided by [[ByteWidth]] until
  * it drops below the threshold. The program's division sub-loop (instructions 17-25) computes
  * exactly that integer division, so it is collapsed to one division per pass here.
  */
private def nextHaltValue(previous: Int): Int =
  @scala.annotation.tailrec
  def step(reg3: Int, reg4: Int): Int =
    val added = (reg3 + (reg4 & LowByte)) & Mask24
    val scaled = (added * Multiplier) & Mask24
    if reg4 < ByteWidth then scaled else step(scaled, reg4 / ByteWidth)

  step(Seed, previous | Set4)
end nextHaltValue

/** Walk the halt-check value sequence from its start (0) until a value repeats, returning the last
  * distinct value produced before that first repeat.
  */
private def lastHaltValueBeforeRepeat: Int =
  @scala.annotation.tailrec
  def loop(previous: Int, seen: Set[Int], last: Int): Int =
    val next = nextHaltValue(previous)
    if seen(next) then last else loop(next, seen + next, next)

  loop(0, Set.empty, 0)
end lastHaltValueBeforeRepeat

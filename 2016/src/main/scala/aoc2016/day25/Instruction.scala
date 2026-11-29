package aoc2016.day25

/** The Day 25 assembunny instructions: the Day 23 set plus `out`, which transmits a value as the
  * next clock signal. The puzzle input uses no `tgl`, so the toggle instruction is not modelled.
  */
enum Instruction:
  case Copy(source: Value, target: Register)
  case Increment(register: Register)
  case Decrement(register: Register)
  case JumpNotZero(source: Value, offset: Value)
  case Out(source: Value)

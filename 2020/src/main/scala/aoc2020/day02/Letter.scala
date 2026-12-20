package aoc2020.day02

/** The single letter a password policy constrains. */
opaque type Letter = Char

private[day02] def letter(value: Char): Letter = value

private[day02] def letterValue(value: Letter): Char = value

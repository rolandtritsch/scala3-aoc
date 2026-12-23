package aoc2025.day10

/** Exact rational arithmetic with a positive normalized denominator. */
private final case class Fraction(num: Long, den: Long):
  def +(other: Fraction): Fraction = fraction(num * other.den + other.num * den, den * other.den)
  def -(other: Fraction): Fraction = fraction(num * other.den - other.num * den, den * other.den)
  def *(other: Fraction): Fraction = fraction(num * other.num, den * other.den)
  def /(other: Fraction): Fraction = fraction(num * other.den, den * other.num)
  def isZero: Boolean = num == 0

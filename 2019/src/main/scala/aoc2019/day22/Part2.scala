package aoc2019.day22

import aoc2019.day22.Technique.*

private val BigDeckSize = 119315717514047L
private val LargeNumber = 101741582076661L

def part2(input: Input): Long =
  // Each technique over position x can be expressed as (a * x + b) mod m
  // We compose all techniques (in the FORWARD direction) and then compute the
  // INVERSE to answer: "what card ends up at position 2020 after shuffling?"
  //
  // Forward mapping: position x (in original deck) -> position in shuffled deck
  // We want: what card (original position) ends up at position 2020?
  // That is: inverse_function(2020)
  //
  // Then repeating the shuffle N times: inverse_function^N(2020)
  // If f(x) = (a*x + b) mod M, then f^n(x) = (a^n*x + b*(a^n-1)/(a-1)) mod M

  val m = BigInt(BigDeckSize)
  val repeats = BigInt(LargeNumber)

  // Compute the forward transformation coefficients (a, b) for the entire shuffle
  val (a_fwd, b_fwd) = composeForward(input.techniques, m)

  // Compute the inverse: f_inv(y) = (a_inv * y + b_inv) mod m
  // where a_inv = a^(-1) mod m, b_inv = -a_inv * b mod m
  val a_inv = a_fwd.modInverse(m)
  val b_inv = ((-a_inv) * b_fwd).mod(m)

  // Apply f_inv `repeats` times: f_inv^N(y)
  val (a_pow, b_pow) = repeatLinear(repeats, a_inv, b_inv, m)

  // Evaluate at position 2020
  val answer = ((a_pow * BigInt(2020)) + b_pow).mod(m)
  answer.toLong
end part2

/** Compose all techniques in forward order into a single linear function (a, b): f(x) = (a * x + b)
  * mod m The techniques are applied in the given order, and we track where each position maps.
  */
private def composeForward(techniques: Vector[Technique], m: BigInt): (BigInt, BigInt) = techniques
  .foldLeft((BigInt(1), BigInt(0))) { case ((a, b), technique) =>
    technique match
      case DealIntoNewStack =>
        // Forward: x -> m-1-x = (-1)*x + (m-1)
        val newA = (a * BigInt(-1)).mod(m)
        val newB = (b * BigInt(-1) + (m - 1)).mod(m)
        (newA, newB)
      case Cut(n) =>
        // Forward: x -> (x - n) mod m = 1*x + (-n mod m)
        val newB = (b - n).mod(m)
        (a, newB)
      case DealWithIncrement(n) =>
        // Forward: x -> (x * n) mod m = n*x + 0
        val newA = (a * n).mod(m)
        val newB = (b * n).mod(m)
        (newA, newB)
  }
end composeForward

/** Compute applying linear function f(x) = (a*x + b) mod m, `n` times. f^n(x) = (a^n * x + b * (a^n -
  * 1) / (a - 1)) mod m, when a != 1. f^n(x) = (x + n * b) mod m, when a == 1.
  */
private def repeatLinear(n: BigInt, a: BigInt, b: BigInt, m: BigInt): (BigInt, BigInt) =
  if a == BigInt(1) then (BigInt(1), (b * n).mod(m))
  else
    val powA = a.modPow(n, m)
    // b * (a^n - 1) * (a - 1)^(-1) mod m
    val denom = (a - 1).modInverse(m)
    val newB = (b * (powA - 1) * denom).mod(m)
    (powA, newB)
end repeatLinear

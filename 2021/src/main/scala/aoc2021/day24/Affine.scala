package aoc2021.day24

/** A register value that is affine in the unknown high part `q` of a block's incoming `z`:
  * `slope * q + offset`.
  *
  * A block inherits only `z` from earlier blocks. Writing that `z` as `modulus * q + residue`, with
  * the residue fixed and `q` any non-negative integer, keeps every register of the block affine in
  * `q`: `mod` and `div` only act on values whose `q` coefficient is a multiple of the divisor, and
  * `eql` only compares values whose `q` coefficient is zero. Each operation below returns `None`
  * when a value leaves that shape, which the block analysis reports as a typed error instead of
  * guessing.
  */
final case class Affine(slope: Long, offset: Long):

  /** The sum of this value and `other`. */
  def plus(other: Affine): Affine = Affine(slope + other.slope, offset + other.offset)

  /** The product of this value and `other`, or None when the product would no longer be affine. */
  def times(other: Affine): Option[Affine] = Option.when(slope == 0 || other.slope == 0)(Affine(
    slope * other.offset + other.slope * offset,
    offset * other.offset,
  ))

  /** This value divided by `divisor`, truncating toward zero, or None when the quotient would not
    * be affine in `q`. Both values are non-negative because `q` is non-negative.
    */
  def truncatedDiv(divisor: Affine): Option[Affine] = Option.when(
    divisor.slope == 0 && divisor.offset > 0 && slope >= 0 && offset >= 0 &&
      slope % divisor.offset == 0
  )(Affine(slope / divisor.offset, offset / divisor.offset))

  /** This value modulo `divisor`, or None unless the remainder is independent of `q`. */
  def modulo(divisor: Affine): Option[Affine] = Option.when(
    divisor.slope == 0 && divisor.offset > 0 && slope >= 0 && offset >= 0 &&
      slope % divisor.offset == 0
  )(Affine(0L, offset % divisor.offset))

  /** One when the two values agree for every `q`, zero when they never agree, None otherwise. */
  def eql(other: Affine): Option[Affine] = Option
    .when(slope == other.slope)(Affine(0L, if offset == other.offset then 1L else 0L))

end Affine

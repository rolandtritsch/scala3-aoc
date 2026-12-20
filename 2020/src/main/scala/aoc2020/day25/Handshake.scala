package aoc2020.day25

/** The modulus every transform reduces by.
  *
  * 20201227 is prime and 20201226 = 2 * 3 * 29 * 116099; the base subject 7 is a primitive root
  * modulo it, so its powers cover every nonzero residue and each valid public key has exactly one
  * loop size in `0 ..< 20201226`.
  */
private[day25] val modulus: Long = 20201227L

/** The subject number both devices transform to derive their public keys. */
private[day25] val baseSubjectNumber: Long = 7L

/** Apply the transform `size` times to `subject`, starting from the value 1. */
private[day25] def transform(subject: Long, size: LoopSize): Long =
  @scala.annotation.tailrec
  def loop(value: Long, remaining: Int): Long =
    if remaining <= 0 then value else loop(value * subject % modulus, remaining - 1)

  loop(1L, loopSizeValue(size))
end transform

/** The public key a device derives by transforming the base subject with its loop size. */
def publicKeyFor(size: LoopSize): PublicKey = publicKey(transform(baseSubjectNumber, size))

/** The loop size whose transform of the base subject yields `key`.
  *
  * Powers of the base are searched from loop size 0 upward and the search stops if they wrap back
  * to 1 without a match; that cannot happen for a key `parse` accepts, because the base is a
  * primitive root.
  */
def loopSizeFor(key: PublicKey): Option[LoopSize] =
  @scala.annotation.tailrec
  def loop(value: Long, applied: Int): Option[LoopSize] =
    if value == publicKeyValue(key) then Some(loopSize(applied))
    else if applied > 0 && value == 1L then None
    else loop(value * baseSubjectNumber % modulus, applied + 1)

  loop(1L, 0)
end loopSizeFor

/** The encryption key: `subject` (the other device's public key) transformed with `size`. */
def encryptionKeyFor(subject: PublicKey, size: LoopSize): EncryptionKey =
  encryptionKey(transform(publicKeyValue(subject), size))

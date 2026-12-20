package aoc2020.day25

/** A device's public key: a nonzero residue modulo the handshake modulus. */
opaque type PublicKey = Long

private[day25] def publicKey(value: Long): PublicKey = value

private[day25] def publicKeyValue(key: PublicKey): Long = key

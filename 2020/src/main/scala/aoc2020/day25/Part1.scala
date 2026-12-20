package aoc2020.day25

/** Encryption key the handshake establishes: the door's public key transformed with the card's loop
  * size.
  *
  * `parse` accepts only nonzero residues and the base subject spans all of them, so a validated
  * input always yields a key; `None` keeps the function total for an unreachable key.
  */
def part1(input: Input): Option[EncryptionKey] = loopSizeFor(input.cardPublicKey)
  .map(size => encryptionKeyFor(input.doorPublicKey, size))

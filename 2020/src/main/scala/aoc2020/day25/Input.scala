package aoc2020.day25

/** The two public keys the card and door transmit to each other.
  *
  * The encryption key is symmetric: transforming the door's key with the card's loop size equals
  * transforming the card's key with the door's, so the input's line order does not change it.
  */
final case class Input(cardPublicKey: PublicKey, doorPublicKey: PublicKey)

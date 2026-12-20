package aoc2020.day25

/** The shared encryption key both devices derive from the handshake. */
opaque type EncryptionKey = Long

private[day25] def encryptionKey(value: Long): EncryptionKey = value

private[day25] def encryptionKeyValue(key: EncryptionKey): Long = key

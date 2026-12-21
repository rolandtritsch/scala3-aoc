package aoc2020.day14

/** Sum of every value left in memory after Part Two's address-decoding rules run to completion. */
def part2(input: Input): Long =
  val decoder = input.instructions.foldLeft(Decoder(Option.empty[Mask], Map.empty))(decode)
  decoder.memory.values.foldLeft(0L)(_ + _)

/** Execute one instruction; a write before any mask uses the address unchanged. */
private def decode(decoder: Decoder, instruction: Instruction): Decoder = instruction match
  case Instruction.SetMask(mask)         => decoder.copy(mask = Option(mask))
  case Instruction.Write(address, value) => write(decoder, address, value)

/** Write the value to every memory cell the mask decodes the address into. */
private def write(decoder: Decoder, address: Long, value: Long): Decoder =
  val cells = decoder.mask.fold(Seq(address))(maskAddress(_, address))
  decoder
    .copy(memory = cells.foldLeft(decoder.memory)((memory, cell) => memory.updated(cell, value)))

/** Overwrite each fixed mask bit with 0 or 1, then expand every floating bit into both addresses.
  */
private def maskAddress(mask: Mask, address: Long): Seq[Long] =
  val (base, floating) = mask.bits.zipWithIndex
    .foldLeft((address, Seq.empty[Int])) { case ((current, positions), (bit, index)) =>
      val position = mask.bits.length - 1 - index
      bit match
        case MaskBit.Zero     => (current, positions)
        case MaskBit.One      => (current | (1L << position), positions)
        case MaskBit.Floating => (current & ~(1L << position), positions :+ position)
    }
  expandFloating(base, floating)
end maskAddress

/** Every address reachable by leaving each floating bit position cleared or setting it. */
private def expandFloating(base: Long, positions: Seq[Int]): Seq[Long] = positions
  .foldLeft(Seq(base)) { (addresses, position) =>
    val bit = 1L << position
    addresses.flatMap(current => Seq(current, current | bit))
  }

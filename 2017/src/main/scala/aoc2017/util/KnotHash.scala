package aoc2017.util

def knotHash(input: String): String =
  val asciiLengths = input.getBytes("US-ASCII").map(_.toInt & 0xff).toSeq
  val lengths = asciiLengths ++ Seq(17, 31, 73, 47, 23)
  val listSize = 256
  val rounds = 64

  val sparseHash = runKnotHash(lengths, listSize, rounds)
  val denseHash = sparseHash.grouped(16).map(_.reduce(_ ^ _)).toArray
  denseHash.map(b => f"$b%02x").mkString

end knotHash

private def runKnotHash(lengths: Seq[Int], listSize: Int, rounds: Int): Array[Int] =
  val initialList = Array.tabulate(listSize)(identity)

  def reverseSublist(list: Array[Int], currentPos: Int, length: Int): Unit =
    for i <- 0 until length / 2 do
      val idx1 = (currentPos + i) % listSize
      val idx2 = (currentPos + length - 1 - i) % listSize
      val temp = list(idx1)
      list(idx1) = list(idx2)
      list(idx2) = temp
  end reverseSublist

  @scala.annotation.tailrec
  def processRound(list: Array[Int], currentPos: Int, skipSize: Int, round: Int): Array[Int] =
    if round >= rounds then list
    else
      val (newList, newPos, newSkip) = lengths
        .foldLeft((list, currentPos, skipSize)) { case ((accList, pos, skip), length) =>
          reverseSublist(accList, pos, length)
          val newPos = (pos + length + skip) % listSize
          val newSkip = skip + 1
          (accList, newPos, newSkip)
        }
      processRound(newList, newPos, newSkip, round + 1)
  end processRound

  processRound(initialList, 0, 0, 0)

end runKnotHash

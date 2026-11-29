package aoc2017.day03

def part1(input: Input): Int =
  val n = input.value
  if n == 1 then 0
  else
    val k = math.ceil((math.sqrt(n.toDouble) - 1) / 2).toInt
    val maxVal = (2 * k + 1) * (2 * k + 1)

    val br = maxVal
    val bl = maxVal - 2 * k
    val tl = maxVal - 4 * k
    val tr = maxVal - 6 * k

    val (x, y) =
      if n > bl then
        val offset = n - bl
        (-k + offset, -k)
      else if n > tl then
        val offset = n - tl
        (-k, k - offset)
      else if n > tr then
        val offset = n - tr
        (k - offset, k)
      else
        val prevMax = if k > 0 then (2 * (k - 1) + 1) * (2 * (k - 1) + 1) else 0
        val offset = n - prevMax - 1
        (k, -k + 1 + offset)

    math.abs(x) + math.abs(y)

end part1

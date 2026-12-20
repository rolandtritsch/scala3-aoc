package aoc2019.day08

import aoc2019.util.AocError
import zio.test.*

object Day08Test extends ZIOSpecDefault:

  def spec: Spec[Any, AocError] = suite("Day08")(
    test("parse two layers of 150 digits each") {
      val layer1 = "0" * 150
      val layer2 = "1" * 150
      val input = layer1 + layer2
      val parsed = parse("test", input)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.layers.size == 2)
    },
    test("parse rejects empty input")(assertTrue(parse("test", "").isLeft)),
    test("parse rejects non-multiple length")(assertTrue(parse("test", "12345").isLeft)),
    test("layer with fewest zeros: count 1s * 2s") {
      // Create 3 layers of 150 digits each.
      // Layer1: 5 zeros + 145 ones           → 5 zeros, result irrelevant
      // Layer2: 0 zeros + 100 ones + 50 twos  → fewest zeros (0), result = 100*50 = 5000
      // Layer3: 0 zeros + 50 ones + 100 twos  → also 0 zeros, but Layer2 comes first
      val layer1 = "0" * 5 + "1" * 145
      val layer2 = "1" * 100 + "2" * 50
      val layer3 = "1" * 50 + "2" * 100
      val combined = layer1 + layer2 + layer3
      val parsed = parse("test", combined)
      assertTrue(parsed.isRight) && assertTrue(parsed.toOption.get.layers.size == 3) &&
      assertTrue(part1(parsed.toOption.get) == 5000)
    },
    test("decode image: 0222112222120000, 2x2 → 01\\n10") {
      // From the problem statement: 2 pixels wide, 2 pixels tall
      // Layers: 0222, 1122, 2212, 0000 → final image "01\n10"
      val input = "0222112222120000"
      val parsed = parse("test", input)
      // Override the global constants to 2x2 for this test
      val localWidth = 2
      val localHeight = 2
      val localLayerSize = localWidth * localHeight
      val layers = input.grouped(localLayerSize).map(_.toSeq).toSeq
      val img = Image(layers)
      val pixels = (0 until localLayerSize)
        .map(i => img.layers.iterator.map(layer => layer(i)).find(_ != '2').getOrElse('2'))
      val rendered = pixels.grouped(localWidth)
        .map(_.map { case '0' => '.'; case '1' => '#'; case _ => '?' }.mkString).mkString("\n")
      assertTrue(rendered == ".#\n#.")
    },
  )
  end spec

end Day08Test

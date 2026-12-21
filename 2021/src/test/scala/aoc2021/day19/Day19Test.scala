package aoc2021.day19

import zio.test.*

object Day19Test extends ZIOSpecDefault:

  private val example = """--- scanner 0 ---
                          |404,-588,-901
                          |528,-643,409
                          |-838,591,734
                          |390,-675,-793
                          |-537,-823,-458
                          |-485,-357,347
                          |-345,-311,381
                          |-661,-816,-575
                          |-876,649,763
                          |-618,-824,-621
                          |553,345,-567
                          |474,580,667
                          |-447,-329,318
                          |-584,868,-557
                          |544,-627,-890
                          |564,392,-477
                          |455,729,728
                          |-892,524,684
                          |-689,845,-530
                          |423,-701,434
                          |7,-33,-71
                          |630,319,-379
                          |443,580,662
                          |-789,900,-551
                          |459,-707,401
                          |
                          |--- scanner 1 ---
                          |686,422,578
                          |605,423,415
                          |515,917,-361
                          |-336,658,858
                          |95,138,22
                          |-476,619,847
                          |-340,-569,-846
                          |567,-361,727
                          |-460,603,-452
                          |669,-402,600
                          |729,430,532
                          |-500,-761,534
                          |-322,571,750
                          |-466,-666,-811
                          |-429,-592,574
                          |-355,545,-477
                          |703,-491,-529
                          |-328,-685,520
                          |413,935,-424
                          |-391,539,-444
                          |586,-435,557
                          |-364,-763,-893
                          |807,-499,-711
                          |755,-354,-619
                          |553,889,-390
                          |
                          |--- scanner 2 ---
                          |649,640,665
                          |682,-795,504
                          |-784,533,-524
                          |-644,584,-595
                          |-588,-843,648
                          |-30,6,44
                          |-674,560,763
                          |500,723,-460
                          |609,671,-379
                          |-555,-800,653
                          |-675,-892,-343
                          |697,-426,-610
                          |578,704,681
                          |493,664,-388
                          |-671,-858,530
                          |-667,343,800
                          |571,-461,-707
                          |-138,-166,112
                          |-889,563,-600
                          |646,-828,498
                          |640,759,510
                          |-630,509,768
                          |-681,-892,-333
                          |673,-379,-804
                          |-742,-814,-386
                          |577,-820,562
                          |
                          |--- scanner 3 ---
                          |-589,542,597
                          |605,-692,669
                          |-500,565,-823
                          |-660,373,557
                          |-458,-679,-417
                          |-488,449,543
                          |-626,468,-788
                          |338,-750,-386
                          |528,-832,-391
                          |562,-778,733
                          |-938,-730,414
                          |543,643,-506
                          |-524,371,-870
                          |407,773,750
                          |-104,29,83
                          |378,-903,-323
                          |-778,-728,485
                          |426,699,580
                          |-438,-605,-362
                          |-469,-447,-387
                          |509,732,623
                          |647,635,-688
                          |-868,-804,481
                          |614,-800,639
                          |595,780,-596
                          |
                          |--- scanner 4 ---
                          |727,592,562
                          |-293,-554,779
                          |441,611,-461
                          |-714,465,-776
                          |-743,427,-804
                          |-660,-479,-426
                          |832,-632,460
                          |927,-485,-438
                          |408,393,-506
                          |466,436,-512
                          |110,16,151
                          |-258,-428,682
                          |-393,719,612
                          |-211,-452,876
                          |808,-476,-593
                          |-575,615,604
                          |-485,667,467
                          |-680,325,-822
                          |-627,-443,-432
                          |872,-547,-609
                          |833,512,582
                          |807,604,487
                          |839,-516,451
                          |891,-625,532
                          |-652,-548,-490
                          |30,-46,-14""".stripMargin

  def spec: Spec[Any, Any] = suite("Day19")(
    test("parse accepts the official example"):
      val parsed = parse("test", example)
      assertTrue(
        parsed.map(_.scanners.length) == Right(5),
        parsed.exists(_.scanners.headOption.exists(
          _.beacons == Vector(
            Point3(404, -588, -901),
            Point3(528, -643, 409),
            Point3(-838, 591, 734),
            Point3(390, -675, -793),
            Point3(-537, -823, -458),
            Point3(-485, -357, 347),
            Point3(-345, -311, 381),
            Point3(-661, -816, -575),
            Point3(-876, 649, 763),
            Point3(-618, -824, -621),
            Point3(553, 345, -567),
            Point3(474, 580, 667),
            Point3(-447, -329, 318),
            Point3(-584, 868, -557),
            Point3(544, -627, -890),
            Point3(564, 392, -477),
            Point3(455, 729, 728),
            Point3(-892, 524, 684),
            Point3(-689, 845, -530),
            Point3(423, -701, 434),
            Point3(7, -33, -71),
            Point3(630, 319, -379),
            Point3(443, 580, 662),
            Point3(-789, 900, -551),
            Point3(459, -707, 401),
          )
        )),
      )
    ,
    test("parse accepts a trailing newline and tolerance for blank lines"):
      assertTrue(parse("test", s"$example\n\n\n").isRight)
    ,
    test("parse rejects empty input"):
      assertTrue(parse("test", "   \n\n").isLeft)
    ,
    test("parse rejects a malformed scanner header"):
      assertTrue(parse("test", "--- scanner x ---\n1,2,3").isLeft)
    ,
    test("parse rejects a scanner with no beacons"):
      assertTrue(parse("test", "--- scanner 0 ---\n").isLeft)
    ,
    test("parse rejects a malformed coordinate line"):
      assertTrue(parse("test", "--- scanner 0 ---\n1,2").isLeft)
    ,
    test("parse rejects a non-integer coordinate"):
      assertTrue(parse("test", "--- scanner 0 ---\n1,2,x").isLeft)
    ,
    test("the 24 orientations are distinct rotations"):
      val rotated = allOrientations.map(orientation => rotate(orientation, Point3(1, 2, 3)))
      assertTrue(allOrientations.length == 24, rotated.distinct.length == 24)
    ,
    test("part1 matches the official example"):
      assertTrue(parse("test", example).flatMap(part1) == Right(79))
    ,
    test("real input: part1"):
      for
        input <- readFile("inputs/Day19.txt")
        result = part1(input)
      yield assertTrue(result == Right(440))
    ,
    test("part2 matches the official example"):
      assertTrue(parse("test", example).flatMap(part2) == Right(3621))
    ,
    test("real input: part2"):
      for
        input <- readFile("inputs/Day19.txt")
        result = part2(input)
      yield assertTrue(result == Right(13382)),
  )
  end spec

end Day19Test

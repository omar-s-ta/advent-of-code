package year2026

import elven.all.*

class Day07Suite extends munit.FunSuite:
  import Day07.*

  val input = Input.Real("year2026/day07.txt")
  val sample1 = Input.Sample("year2026/sample07-1.txt")
  val sample2 = Input.Sample("year2026/sample07-2.txt")

  test("part one"):
    assertEquals(solveOne(sample1), Vec2(10185, 13797))
    assertEquals(solveOne(input), Vec2(14381, 17240))

  test("part two"):
    assertEquals(solveTwo(sample2), Vec2(10185, 13797))
    assertEquals(solveTwo(input), Vec2(13215, 14202))

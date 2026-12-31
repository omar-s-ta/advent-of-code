package year2026

import elven.all.*

class Day06Suite extends munit.FunSuite:
  import Day06.*

  val input = Input.Real("year2026/day06.txt")
  val sample1 = Input.Sample("year2026/sample06-1.txt")
  val sample2 = Input.Sample("year2026/sample06-2.txt")

  test("part one"):
    assertEquals(solveOne(sample1), 6)
    assertEquals(solveOne(input), 1657)

  test("part two"):
    assertEquals(solveTwo(sample2), Point(12, 22))
    assertEquals(solveTwo(input), Point(30, 40))

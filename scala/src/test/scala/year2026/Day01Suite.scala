package year2026

import elven.all.*

class Day01Suite extends munit.FunSuite:
  val input = Input.Sample("year2026/sample01.txt")

  test("part one"):
    assertEquals(Day01.solveOne(input), 186276L)

  test("part two"):
    assertEquals(Day01.solveTwo(input), 193050L)

package year2026

import elven.all.*

class Day08Suite extends munit.FunSuite:
  import Day08.*

  val input = Input.Real("year2026/day08.txt")
  val sample1 = Input.Sample("year2026/sample08-1.txt")
  val sample2 = Input.Sample("year2026/sample08-2.txt")

  test("part one"):
    assertEquals(solveOne(sample1), "dceacbed")
    assertEquals(solveOne(input), "hfcwjvcpqhvwjpqh")

  test("part two"):
    assertEquals(solveTwo(sample2), "edebcaac")
    assertEquals(solveTwo(input), "cwjppcvhfcwjhqhf")

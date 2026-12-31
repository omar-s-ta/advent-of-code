package year2026

import elven.all.*

class Day05Suite extends munit.FunSuite:
  import Day05.*

  val input = Input.Real("year2026/day05.txt")
  val sample1 = Input.Sample("year2026/sample05-1.txt")
  val sample2 = Input.Sample("year2026/sample05-2.txt")

  test("part one"):
    assertEquals(solveOne(sample1), 4268)

  test("part two"):
    assertEquals(solveTwo(sample2), 35332647)

  test("real input"):
    assertEquals(solveOne(input), 18957)
    assertEquals(solveTwo(input), 40767683)

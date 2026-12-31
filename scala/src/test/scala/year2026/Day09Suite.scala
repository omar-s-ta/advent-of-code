package year2026

import elven.all.*

class Day09Suite extends munit.FunSuite:
  import Day09.*

  val input = Input.Real("year2026/day09.txt")
  val sampleOne1 = Input.Sample("year2026/sample09-1-1.txt")
  val sampleOne2 = Input.Sample("year2026/sample09-1-2.txt")
  val sampleOne3 = Input.Sample("year2026/sample09-1-3.txt")
  val sampleOne4 = Input.Sample("year2026/sample09-1-4.txt")

  test("part one"):
    assertEquals(solveOne(sampleOne1), 50104L)
    assertEquals(solveOne(sampleOne3), 290521L)
    assertEquals(solveOne(sampleOne2), 1853455L)
    assertEquals(solveOne(input), 7984704548L)

  test("part two"):
    assertEquals(solveTwo(sampleOne1), 50104L)
    assertEquals(solveTwo(sampleOne3), 662985L)
    assertEquals(solveTwo(sampleOne4), 662985L)
    assertEquals(solveTwo(sampleOne2), 2663193L)
    assertEquals(solveTwo(input), 8771038389L)

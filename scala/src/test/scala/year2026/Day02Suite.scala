package year2026

import elven.all.*

class Day02Suite extends munit.FunSuite:
  import Day02.*

  val program = Input.Real("year2026/day02.txt")

  test("part one"):
    assertEquals(solveOne(Input.Inline("roygbv")), 11L)
    assertEquals(solveOne(Input.Inline("vbgyor")), 30L)
    assertEquals(solveOne(Input.Inline("vvvvvv")), 35L)
    assertEquals(solveOne(program), 3756L)

  test("part two"):
    assertEquals(solveTwo(Input.Inline("rybryb")), 32L)
    assertEquals(solveTwo(Input.Inline("vrvbvg")), 33L)
    assertEquals(solveTwo(Input.Inline("groovyyoyo")), 55L)
    assertEquals(solveTwo(Input.Inline("roygbvroygbvroygbv")), 103L)
    assertEquals(solveTwo(program), 6247L)

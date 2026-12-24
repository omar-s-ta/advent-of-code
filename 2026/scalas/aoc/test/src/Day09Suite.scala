class Day09Suite extends munit.FunSuite:
  import Day09.*

  val input = Input.Real("day09.txt")
  val sampleOne1 = Input.Sample("sample09-1-1.txt")
  val sampleOne2 = Input.Sample("sample09-1-2.txt")
  val sampleOne3 = Input.Sample("sample09-1-3.txt")
  val sample2 = Input.Sample("sample09-2.txt")

  test("part one"):
    assertEquals(solveOne(sampleOne1), 50104L)
    assertEquals(solveOne(sampleOne3), 290521L)
    assertEquals(solveOne(sampleOne2), 1853455L)
    assertEquals(solveOne(input), 7984704548L)

  test("part two"):
    assertEquals(solveTwo(sample2), 0L)

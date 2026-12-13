class Day06Suite extends munit.FunSuite:
  import Day06.*

  val input = Input("day06.txt")
  val sample1 = Input("sample06-1.txt")
  val sample2 = Input("sample06-2.txt")

  test("part one"):
    assertEquals(solveOne(sample1), 6)
    assertEquals(solveOne(input), 1657)

  test("part two"):
    assertEquals(solveTwo(sample2), 0)

class Day01Suite extends munit.FunSuite:
  val input = Input.read("sample01.txt")

  test("part one"):
    assertEquals(Day01.solve(input)(using Ordering[Int].reverse), 186276L)

  test("part two"):
    assertEquals(Day01.solve(input), 193050L)

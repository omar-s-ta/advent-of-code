class Day02Suite extends munit.FunSuite:
  import Day02.*

  val program = Input.Real("day02.txt")

  test("part one"):
    assertEquals(solveOne(program), 3756L)

  test("part two"):
    assertEquals(solveTwo(program), 6247L);

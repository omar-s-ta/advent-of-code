class Day02Suite extends munit.FunSuite:
  import Day02.*

  val program = Input.read("day02.txt")

  test("part one"):
    assertEquals(solveOne("roygbv"), 11L)
    assertEquals(solveOne("vbgyor"), 30L)
    assertEquals(solveOne("vvvvvv"), 35L)
    assertEquals(solveOne(program), 3756L)

  test("part two"):
    assertEquals(solveTwo("rybryb"), 32L)
    assertEquals(solveTwo("vrvbvg"), 33L)
    assertEquals(solveTwo("roygbvroygbvroygbv"), 103L)
    assertEquals(solveTwo("groovyyoyo"), 55L)
    assertEquals(solveTwo(program), 6247L);

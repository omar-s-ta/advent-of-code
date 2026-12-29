class IterateSuite extends munit.FunSuite:

  test("times: n = 0 returns start without calling f"):
    var calls = 0
    val res = Iterate.times("seed", 0): s =>
      calls += 1
      s + "!"
    assertEquals(res, "seed")
    assertEquals(calls, 0)

  test("times: composes f n times in order"):
    assertEquals(Iterate.times(1, 1)(_ * 2 + 1), 3)
    assertEquals(Iterate.times(1, 2)(_ * 2 + 1), 7)
    assertEquals(Iterate.times(1, 3)(_ * 2 + 1), 15)
    assertEquals(Iterate.times(Direction.Up, 3)(_.turnRight), Direction.Left)

  test("times: negative n throws without calling f"):
    var calls = 0
    intercept[IllegalArgumentException]:
      Iterate.times(10, -1): x =>
        calls += 1
        x + 1
    assertEquals(calls, 0)

  test("fixedPoint: stops at first x where f(x) == x"):
    var calls = 0
    val res = Iterate.fixedPoint(10): x =>
      calls += 1
      x / 2
    // 10 -> 5 -> 2 -> 1 -> 0 -> 0
    assertEquals(res, 0)
    assertEquals(calls, 5)

  test("fixedPoint: immediate fixed point checks f once"):
    var calls = 0
    val res = Iterate.fixedPoint(Set(1, 2)): s =>
      calls += 1
      s + 1
    assertEquals(res, Set(1, 2))
    assertEquals(calls, 1)

  test("terminal: steps while Some and returns last state before None"):
    var calls = 0
    val res = Iterate.terminal(6): n =>
      calls += 1
      Option.when(n > 1)(if n % 2 == 0 then n / 2 else 3 * n + 1)
    // 6 -> 3 -> 10 -> 5 -> 16 -> 8 -> 4 -> 2 -> 1 -> None
    assertEquals(res, 1)
    assertEquals(calls, 9)

  test("terminal: immediate None returns start"):
    var calls = 0
    val res = Iterate.terminal(42): _ =>
      calls += 1
      None
    assertEquals(res, 42)
    assertEquals(calls, 1)

  test("1M steps: stack-safe across times, fixedPoint, and terminal"):
    val n = 1_000_000
    assertEquals(Iterate.times(0, n)(_ + 1), n)
    assertEquals(Iterate.fixedPoint(n)(x => if x > 0 then x - 1 else 0), 0)
    assertEquals(Iterate.terminal(n)(x => Option.when(x > 0)(x - 1)), 0)

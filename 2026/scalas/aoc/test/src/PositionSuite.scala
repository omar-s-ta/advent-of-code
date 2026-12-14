class PositionSuite extends munit.FunSuite:

  // Position + Direction: 2D array, rows grow down

  test("Direction: usable at all (values exists when cases are built)"):
    assertEquals(Direction.values.length, 4)

  test("Direction: turns"):
    assertEquals(Direction.Up.turnRight, Direction.Right)
    assertEquals(Direction.Up.turnLeft, Direction.Left)
    assertEquals(Direction.Left.opposite, Direction.Right)
    for d <- Direction.values do
      assertEquals(d.turnRight.turnLeft, d)
      assertEquals(d.turnRight.turnRight, d.opposite)

  test("Position: Up lowers the row, Right raises the col"):
    val p = Position(row = 2, col = 5)
    assertEquals(p + Direction.Up, Position(1, 5))
    assertEquals(p + Direction.Right, Position(2, 6))
    assertEquals(p - Direction.Up, p + Direction.Down)
    assertEquals(p + Direction.Down.move(3), Position(5, 5))

  test("Position: arithmetic and manhattan"):
    val p = Position(2, 5)
    assertEquals(p + Position(1, 1), Position(3, 6))
    assertEquals(p - Position(1, 1), Position(1, 4))
    assertEquals(p * 2, Position(4, 10))
    assertEquals(p.manhattan(Position(0, 0)), 7)
    assertEquals(Position(5, 7).wrap(4, 4), Position(1, 3))

  test("Position: hypoth is the straight-line distance"):
    assertEquals(Position(1, 1).hypoth(Position(4, 5)), 5.0) // 3-4-5
    assertEquals(Position(4, 5).hypoth(Position(1, 1)), 5.0) // symmetric
    assertEquals(Position(2, 5).hypoth(Position(2, 5)), 0.0)
    assertEqualsDouble(
      Position(0, 0).hypoth(Position(1, 1)),
      math.sqrt(2),
      1e-12
    )

  // Point + Cardinal: Cartesian, y grows up

  test("Cardinal: usable at all"):
    assertEquals(Cardinal.values.length, 4)

  test("Cardinal: turns"):
    assertEquals(Cardinal.Up.turnRight, Cardinal.Right)
    assertEquals(Cardinal.Up.turnLeft, Cardinal.Left)
    assertEquals(Cardinal.Down.opposite, Cardinal.Up)
    for c <- Cardinal.values do
      assertEquals(c.turnRight.turnLeft, c)
      assertEquals(c.turnRight.turnRight, c.opposite)

  test("Point: Up raises y, Right raises x"):
    val p = Point(x = 2, y = 5)
    assertEquals(p + Cardinal.Up, Point(2, 6))
    assertEquals(p + Cardinal.Right, Point(3, 5))
    assertEquals(p - Cardinal.Up, p + Cardinal.Down)
    assertEquals(p + Cardinal.Left.move(3), Point(-1, 5))

  test("Point: arithmetic and manhattan"):
    val p = Point(2, 5)
    assertEquals(p + Point(1, 1), Point(3, 6))
    assertEquals(p - Point(1, 1), Point(1, 4))
    assertEquals(p * 2, Point(4, 10))
    assertEquals(p.manhattan(Point(-1, 1)), 7)

  test("Point: hypoth is the straight-line distance"):
    assertEquals(Point(-1, -1).hypoth(Point(2, 3)), 5.0) // 3-4-5
    assertEquals(Point(2, 3).hypoth(Point(-1, -1)), 5.0) // symmetric
    assertEquals(Point(2, 5).hypoth(Point(2, 5)), 0.0)
    assertEqualsDouble(Point(0, 0).hypoth(Point(1, 1)), math.sqrt(2), 1e-12)

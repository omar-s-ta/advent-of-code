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

  // Point turns and flips

  val right = Point(1, 0)
  val up = Point(0, 1)

  test("Point: turnRight is clockwise, turnLeft counter-clockwise"):
    assertEquals(up.turnRight, right)
    assertEquals(right.turnRight, Point(0, -1))
    assertEquals(right.turnLeft, up)
    assertEquals(up.turnLeft, Point(-1, 0))

  test("Point: four turns, or a turn and its opposite, change nothing"):
    val p = Point(2, 5)
    assertEquals(p.turnRight.turnRight.turnRight.turnRight, p)
    assertEquals(p.turnRight.turnLeft, p)
    assertEquals(p.turnRight.turnRight, Point(-2, -5))

  test("Point: turns match Cardinal turns"):
    val p = Point(2, 5)
    for c <- Cardinal.values do
      assertEquals((p + c).turnRight, p.turnRight + c.turnRight)
      assertEquals((p + c).turnLeft, p.turnLeft + c.turnLeft)

  test("Point: flips mirror one axis, twice changes nothing"):
    val p = Point(2, 5)
    assertEquals(p.flipX, Point(-2, 5))
    assertEquals(p.flipY, Point(2, -5))
    assertEquals(p.flipX.flipX, p)
    assertEquals(p.flipX.flipY, p.turnRight.turnRight) // both flips = 180°

  // Direction8: 8 steps on a 2D array, rows grow down

  test("Direction8: 8 distinct one-cell steps, 4 orthogonal and 4 diagonal"):
    assertEquals(Direction8.values.length, 8)
    assertEquals(Direction8.values.map(d => (d.dr, d.dc)).distinct.length, 8)
    for d <- Direction8.values do
      assert(d.dr.abs <= 1 && d.dc.abs <= 1 && (d.dr, d.dc) != (0, 0), d)
    assertEquals(Direction8.orthogonal.length, 4)
    assertEquals(Direction8.diagonal.length, 4)
    assert(Direction8.diagonal.forall(_.isDiagonal))
    assert(!Direction8.orthogonal.exists(_.isDiagonal))

  test("Direction8: turns"):
    assertEquals(Direction8.Up.turnRight, Direction8.UpRight)
    assertEquals(Direction8.Up.turnLeft, Direction8.UpLeft)
    assertEquals(Direction8.Up.turnRight90, Direction8.Right)
    assertEquals(Direction8.UpRight.turnLeft90, Direction8.UpLeft)
    assertEquals(Direction8.UpRight.opposite, Direction8.DownLeft)
    for d <- Direction8.values do
      assertEquals(d.turnRight.turnLeft, d)
      assertEquals(d.turnRight90, d.turnRight.turnRight)
      assertEquals(d.turnRight90.turnRight90, d.opposite)
      assertEquals(d.rotate(8), d)
      assertEquals(d.rotate(-1), d.turnLeft)
      assertEquals(d.rotate(-9), d.turnLeft) // wraps below zero

  test("Direction8: opposite negates the step"):
    for d <- Direction8.values do
      assertEquals((d.opposite.dr, d.opposite.dc), (-d.dr, -d.dc))

  test("Direction8 ↔ Direction: same step, round-trip, diagonals have none"):
    for d <- Direction.values do
      assertEquals((d.toDirection8.dr, d.toDirection8.dc), (d.dr, d.dc))
      assertEquals(d.toDirection8.toDirection, Some(d))
      assertEquals(d.turnRight.toDirection8, d.toDirection8.turnRight90)
    for d <- Direction8.diagonal do assertEquals(d.toDirection, None)

  test("Position: Direction8 steps, rows grow down"):
    val p = Position(row = 2, col = 5)
    assertEquals(p + Direction8.UpRight, Position(1, 6))
    assertEquals(p + Direction8.DownLeft, Position(3, 4))
    assertEquals(p - Direction8.UpRight, p + Direction8.DownLeft)
    assertEquals(p + Direction8.DownRight.move(3), Position(5, 8))
    for d <- Direction.values do assertEquals(p + d, p + d.toDirection8)

  // Compass: 8 steps on Cartesian points, y grows up

  test("Compass: 8 distinct one-unit steps, 4 orthogonal and 4 diagonal"):
    assertEquals(Compass.values.length, 8)
    assertEquals(Compass.values.map(c => (c.dx, c.dy)).distinct.length, 8)
    for c <- Compass.values do
      assert(c.dx.abs <= 1 && c.dy.abs <= 1 && (c.dx, c.dy) != (0, 0), c)
    assertEquals(Compass.orthogonal.length, 4)
    assertEquals(Compass.diagonal.length, 4)
    assert(Compass.diagonal.forall(_.isDiagonal))
    assert(!Compass.orthogonal.exists(_.isDiagonal))

  test("Compass: turns"):
    assertEquals(Compass.N.turnRight, Compass.NE)
    assertEquals(Compass.N.turnLeft, Compass.NW)
    assertEquals(Compass.N.turnRight90, Compass.E)
    assertEquals(Compass.NE.turnLeft90, Compass.NW)
    assertEquals(Compass.NE.opposite, Compass.SW)
    for c <- Compass.values do
      assertEquals(c.turnRight.turnLeft, c)
      assertEquals(c.turnRight90, c.turnRight.turnRight)
      assertEquals(c.turnRight90.turnRight90, c.opposite)
      assertEquals(c.rotate(8), c)
      assertEquals(c.rotate(-1), c.turnLeft)
      assertEquals(c.rotate(-9), c.turnLeft) // wraps below zero

  test("Compass: 90° turns match Point turns, including diagonals"):
    for c <- Compass.values do
      assertEquals(c.turnRight90.move(1), c.move(1).turnRight)
      assertEquals(c.turnLeft90.move(1), c.move(1).turnLeft)
      assertEquals(c.opposite.move(1), c.move(1) * -1)

  test("Compass ↔ Cardinal: same step, round-trip, diagonals have none"):
    for c <- Cardinal.values do
      assertEquals((c.toCompass.dx, c.toCompass.dy), (c.dx, c.dy))
      assertEquals(c.toCompass.toCardinal, Some(c))
      assertEquals(c.turnRight.toCompass, c.toCompass.turnRight90)
    for c <- Compass.diagonal do assertEquals(c.toCardinal, None)

  test("Point and Vec2: Compass steps, y grows up"):
    val p = Point(x = 2, y = 5)
    assertEquals(p + Compass.NE, Point(3, 6))
    assertEquals(p + Compass.SW, Point(1, 4))
    assertEquals(p - Compass.NE, p + Compass.SW)
    assertEquals(p + Compass.NW.move(3), Point(-1, 8))
    for c <- Cardinal.values do assertEquals(p + c, p + c.toCompass)
    assertEquals(Vec2(2, 5) + Compass.NE, Vec2(3, 6))
    assertEquals(Vec2(2, 5) - Compass.NE, Vec2(1, 4))

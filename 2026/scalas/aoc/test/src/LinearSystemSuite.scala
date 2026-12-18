class LinearSystemSuite extends munit.FunSuite:
  import LinearSystem.*

  /** Rows as plain numbers: each inner Seq is coefficients then the result. */
  private def solveRows(rows: Seq[Double]*): Option[Vector[Double]] =
    solveMatrix(rows.map(_.toArray).toVector)

  /** Doubles carry rounding noise (2.0000000000000004), so compare with a
    * tolerance.
    */
  private def assertSolution(
    obtained: Option[Vector[Double]],
    expected: Seq[Double]
  )(using munit.Location): Unit =
    obtained match
      case None         => fail(s"expected $expected, got None")
      case Some(values) =>
        assertEquals(values.size, expected.size, s"got $values")
        values
          .lazyZip(expected)
          .foreach: (v, e) =>
            assertEqualsDouble(v, e, 1e-9, s"got $values")

  /** Same as `assertSolution`, for named variables. */
  private def assertNamed[K](
    obtained: Option[Map[K, Double]],
    expected: Map[K, Double]
  )(using munit.Location): Unit =
    obtained match
      case None         => fail(s"expected $expected, got None")
      case Some(values) =>
        assertEquals(values.keySet, expected.keySet, s"got $values")
        for (k, e) <- expected do
          assertEqualsDouble(values(k), e, 1e-9, s"$k in $values")

  // Unique solution: square systems

  test("1 unknown: 4x = 8"):
    assertSolution(solveRows(Seq(4, 8)), Seq(2))

  test("2 unknowns: x + 2y = 5, 3x + 4y = 11"):
    assertSolution(solveRows(Seq(1, 2, 5), Seq(3, 4, 11)), Seq(1, 2))

  test("3 unknowns: the worked example"):
    assertSolution(
      solveRows(Seq(1, 1, 1, 6), Seq(2, 1, -1, 1), Seq(1, -1, 2, 5)),
      Seq(1, 2, 3)
    )

  test("5 unknowns: the traced example, with pivot swaps"):
    assertSolution(
      solveRows(
        Seq(0, 1, 0, 0, 2, 12),
        Seq(1, 2, 2, 3, 3, 38),
        Seq(1, 3, 3, 3, -2, 18),
        Seq(1, 1, 0, -1, 3, 14),
        Seq(-1, 0, 2, 1, 1, 14)
      ),
      Seq(1, 2, 3, 4, 5)
    )

  test("zero in the first pivot position needs a row swap"):
    assertSolution(solveRows(Seq(0, 1, 2), Seq(1, 0, 3)), Seq(3, 2))

  test("negative and fractional answers"):
    // x = -1.5, y = 0.25
    assertSolution(solveRows(Seq(2, 4, -2), Seq(-4, 8, 8)), Seq(-1.5, 0.25))

  test("tiny pivot: partial pivoting keeps the answer accurate"):
    // Without swapping in the larger row, dividing by 1e-12 loses precision
    assertSolution(solveRows(Seq(1e-12, 1, 1), Seq(1, 1, 2)), Seq(1, 1))

  test("large integer answers, like Advent of Code"):
    // x = 123456789, y = 987654321
    assertSolution(
      solveRows(Seq(1, 1, 1111111110), Seq(1, -1, -864197532)),
      Seq(123456789, 987654321)
    )

  test("does not mutate the input rows"):
    val rows = Vector(Array(0.0, 1, 2), Array(1.0, 0, 3))
    val before = rows.map(_.toVector)
    solveMatrix(rows)
    assertEquals(rows.map(_.toVector), before)

  // More equations than unknowns

  test("extra consistent equation is accepted"):
    assertSolution(
      solveRows(Seq(1, 1, 3), Seq(1, -1, -1), Seq(2, 1, 4)),
      Seq(1, 2)
    )

  test("duplicate equation alongside an independent one is accepted"):
    assertSolution(
      solveRows(Seq(1, 1, 2), Seq(1, 1, 2), Seq(1, -1, 0)),
      Seq(1, 1)
    )

  test("extra contradicting equation gives None"):
    assertEquals(solveRows(Seq(1, 1, 3), Seq(1, -1, -1), Seq(2, 1, 9)), None)

  // No single solution

  test("parallel lines (no solution) give None"):
    assertEquals(solveRows(Seq(1, 1, 2), Seq(2, 2, 5)), None)

  test("same line twice (infinitely many solutions) gives None"):
    assertEquals(solveRows(Seq(1, 1, 2), Seq(2, 2, 4)), None)

  test("fewer equations than unknowns gives None"):
    assertEquals(solveRows(Seq(1, 1, 1, 6), Seq(1, -1, 1, 2)), None)

  test("all-zero coefficients give None"):
    assertEquals(solveRows(Seq(0, 0, 0), Seq(0, 0, 0)), None)

  // Input shape

  test("empty input: 0 equations, 0 unknowns, empty solution"):
    assertEquals(solveMatrix(Vector.empty[Row]), Some(Vector.empty))

  test("0 unknowns: 0 = 0 is consistent, 0 = 5 is not"):
    assertEquals(solveRows(Seq(0)), Some(Vector.empty))
    assertEquals(solveRows(Seq(5)), None)

  test("a row with no numbers (not even a right-hand side) gives None"):
    assertEquals(solveMatrix(Vector(Array.empty[Double])), None)

  test("a row that is too short gives None"):
    assertEquals(solveRows(Seq(1, 1, 3), Seq(1, 2)), None)

  test("a row that is too long gives None"):
    assertEquals(solveRows(Seq(1, 1, 3), Seq(1, -1, 5, 9)), None)

  // Named variables: solve[K]

  test("named: 3 variables"):
    assertNamed(
      solve(
        Seq(
          Equation(Map("x" -> 1.0, "y" -> 1.0, "z" -> 1.0), 6.0),
          Equation(Map("x" -> 2.0, "y" -> 1.0, "z" -> -1.0), 1.0),
          Equation(Map("x" -> 1.0, "y" -> -1.0, "z" -> 2.0), 5.0)
        )
      ),
      Map("x" -> 1.0, "y" -> 2.0, "z" -> 3.0)
    )

  test("named: a variable missing from an equation counts as 0"):
    // a = 3, 2b = 8
    assertNamed(
      solve(Seq(Equation(Map("a" -> 1.0), 3.0), Equation(Map("b" -> 2.0), 8.0))),
      Map("a" -> 3.0, "b" -> 4.0)
    )

  test("named: key order inside each Map does not matter"):
    assertNamed(
      solve(
        Seq(
          Equation(Map("y" -> 2.0, "x" -> 1.0), 5.0),
          Equation(Map("x" -> 3.0, "y" -> 4.0), 11.0)
        )
      ),
      Map("x" -> 1.0, "y" -> 2.0)
    )

  test("named: any key type works"):
    enum Var:
      case P, Q
    assertNamed(
      solve(
        Seq(
          Equation(Map(Var.P -> 2.0, Var.Q -> 1.0), 5.0),
          Equation(Map(Var.P -> 1.0, Var.Q -> 3.0), 10.0)
        )
      ),
      Map(Var.P -> 1.0, Var.Q -> 3.0)
    )

  test("named: extra consistent equation is accepted"):
    assertNamed(
      solve(
        Seq(
          Equation(Map("x" -> 1.0, "y" -> 1.0), 3.0),
          Equation(Map("x" -> 1.0, "y" -> -1.0), -1.0),
          Equation(Map("x" -> 2.0, "y" -> 1.0), 4.0)
        )
      ),
      Map("x" -> 1.0, "y" -> 2.0)
    )

  test("named: an equation with no variables must say 0 = 0"):
    val base = Seq(Equation(Map("x" -> 1.0), 7.0))
    assertNamed(
      solve(base :+ Equation(Map.empty[String, Double], 0.0)),
      Map("x" -> 7.0)
    )
    assertEquals(solve(base :+ Equation(Map.empty[String, Double], 5.0)), None)

  test("named: contradiction gives None"):
    assertEquals(
      solve(
        Seq(
          Equation(Map("x" -> 1.0, "y" -> 1.0), 2.0),
          Equation(Map("x" -> 2.0, "y" -> 2.0), 5.0)
        )
      ),
      None
    )

  test("named: fewer equations than variables gives None"):
    assertEquals(solve(Seq(Equation(Map("x" -> 1.0, "y" -> 1.0), 3.0))), None)

  test("named: a variable with only zero coefficients gives None"):
    // x appears but is never constrained
    assertEquals(
      solve(Seq(Equation(Map("x" -> 0.0, "y" -> 1.0), 2.0), Equation(Map("y" -> 2.0), 4.0))),
      None
    )

  test("fixed: variable = value"):
    assertEquals(Equation.fixed("x", 5.0), Equation(Map("x" -> 1.0), 5.0))

  test("fixed: solves on its own"):
    assertNamed(solve(Seq(Equation.fixed("x", 5.0))), Map("x" -> 5.0))

  test("plus: adds a new variable, right-hand side unchanged"):
    assertEquals(
      Equation.fixed("x", 5.0).plus("y", -1.0),
      Equation(Map("x" -> 1.0, "y" -> -1.0), 5.0)
    )

  test("plus: an existing variable has its coefficients added"):
    assertEquals(
      Equation.fixed("x", 5.0).plus("x", 1.0),
      Equation(Map("x" -> 2.0), 5.0)
    )

  test("plus: opposite coefficients cancel to 0"):
    // The variable stays in the Map with coefficient 0
    assertEquals(
      Equation.fixed("x", 5.0).plus("x", -1.0),
      Equation(Map("x" -> 0.0), 5.0)
    )

  test("plus: chained equations solve"):
    // x + y = 3, x − y = −1
    assertNamed(
      solve(
        Seq(
          Equation.fixed("x", 3.0).plus("y", 1.0),
          Equation.fixed("x", -1.0).plus("y", -1.0)
        )
      ),
      Map("x" -> 1.0, "y" -> 2.0)
    )

  test("equalsZero: builds an equation with right-hand side 0"):
    assertEquals(
      Equation.equalsZero("X" -> 2.0, "A" -> -1.0, "B" -> -1.0),
      Equation(Map("X" -> 2.0, "A" -> -1.0, "B" -> -1.0), 0.0)
    )

  test("equalsZero: a variable listed twice has its coefficients added"):
    assertEquals(
      Equation.equalsZero("X" -> 2.0, "A" -> -1.0, "A" -> -1.0),
      Equation(Map("X" -> 2.0, "A" -> -2.0), 0.0)
    )

  test("equalsZero: works inside solve"):
    // A = 4, B = 6, X is between them: 2X − A − B = 0
    assertNamed(
      solve(
        Seq(
          Equation(Map("A" -> 1.0), 4.0),
          Equation(Map("B" -> 1.0), 6.0),
          Equation.equalsZero("X" -> 2.0, "A" -> -1.0, "B" -> -1.0)
        )
      ),
      Map("A" -> 4.0, "B" -> 6.0, "X" -> 5.0)
    )

  test("named: no equations gives an empty solution"):
    assertEquals(
      solve(Seq.empty[Equation[String]]),
      Some(Map.empty[String, Double])
    )

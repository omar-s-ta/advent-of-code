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

  /** Same as `assertSolution`, for named variables. Also checks which variables
    * are undetermined, by default none.
    */
  private def assertNamed[K](
    obtained: Option[Solution[K, Double]],
    expected: Map[K, Double],
    undetermined: Set[K] = Set.empty[K]
  )(using munit.Location): Unit =
    obtained match
      case None           => fail(s"expected $expected, got None")
      case Some(solution) =>
        val values = solution.values
        assertEquals(values.keySet, expected.keySet, s"got $values")
        for (k, e) <- expected do
          assertEqualsDouble(values(k), e, 1e-9, s"$k in $values")
        assertEquals(solution.undetermined, undetermined, "undetermined")

  // solveMatrix: unique solution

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

  test("solveMatrix accepts any IndexedSeq of rows"):
    assertSolution(
      solveMatrix(Array(Array(1.0, 2, 5), Array(3.0, 4, 11)).toIndexedSeq),
      Seq(1, 2)
    )

  // solveMatrix: more equations than unknowns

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

  // solveMatrix: no single solution

  test("parallel lines (no solution) give None"):
    assertEquals(solveRows(Seq(1, 1, 2), Seq(2, 2, 5)), None)

  test("same line twice (infinitely many solutions) gives None"):
    assertEquals(solveRows(Seq(1, 1, 2), Seq(2, 2, 4)), None)

  test("fewer equations than unknowns gives None"):
    assertEquals(solveRows(Seq(1, 1, 1, 6), Seq(1, -1, 1, 2)), None)

  test("all-zero coefficients give None"):
    assertEquals(solveRows(Seq(0, 0, 0), Seq(0, 0, 0)), None)

  // solveMatrix: input shape

  test("empty input: 0 equations, 0 unknowns, empty solution"):
    assertEquals(solveMatrix(Vector.empty[Row[Double]]), Some(Vector.empty))

  test("0 unknowns: 0 = 0 is consistent, 0 = 5 is not"):
    assertEquals(solveRows(Seq(0)), Some(Vector.empty))
    assertEquals(solveRows(Seq(5)), None)

  test("a row with no numbers (not even a right-hand side) gives None"):
    assertEquals(solveMatrix(Vector(Array.empty[Double])), None)

  test("a row that is too short gives None"):
    assertEquals(solveRows(Seq(1, 1, 3), Seq(1, 2)), None)

  test("a row that is too long gives None"):
    assertEquals(solveRows(Seq(1, 1, 3), Seq(1, -1, 5, 9)), None)

  // solve: named variables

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
      solve(
        Seq(Equation(Map("a" -> 1.0), 3.0), Equation(Map("b" -> 2.0), 8.0))
      ),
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

  test("named: fewer equations than variables determines nothing"):
    // x + y = 3 alone fixes neither x nor y
    assertNamed(
      solve(Seq(Equation(Map("x" -> 1.0, "y" -> 1.0), 3.0))),
      Map.empty[String, Double],
      undetermined = Set("x", "y")
    )

  test("named: a variable with only zero coefficients is left out"):
    // x appears but is never constrained; y = 2 still is
    assertNamed(
      solve(
        Seq(
          Equation(Map("x" -> 0.0, "y" -> 1.0), 2.0),
          Equation(Map("y" -> 2.0), 4.0)
        )
      ),
      Map("y" -> 2.0),
      undetermined = Set("x")
    )

  test("named: no equations gives an empty solution"):
    assertEquals(
      solve(Seq.empty[Equation[String, Double]]),
      Some(Solution(Map.empty[String, Double], Set.empty))
    )

  // solve: free variables are left out

  test("free: a − b = 0 and c = 5 determines only c"):
    assertNamed(
      solve(
        Seq(Equation.fixed("a", 0.0).plus("b", -1.0), Equation.fixed("c", 5.0))
      ),
      Map("c" -> 5.0),
      undetermined = Set("a", "b")
    )

  test("free: an unconnected free pair does not block the rest"):
    // Like G is +0,-0 from H when H is never defined
    assertNamed(
      solve(
        Seq(
          Equation.fixed("A", 10.0),
          Equation.fixed("B", 2.0).plus("A", -1.0), // B = A + 2
          Equation.equalsZero("S" -> 2.0, "A" -> -1.0, "B" -> -1.0),
          Equation.fixed("G", 0.0).plus("H", -1.0) // G = H
        )
      ),
      Map("A" -> 10.0, "B" -> 12.0, "S" -> 11.0),
      undetermined = Set("G", "H")
    )

  test("free: clearing above the pivot finds x in x + y + z = 1, y + z = 0"):
    assertNamed(
      solve(
        Seq(
          Equation(Map("x" -> 1.0, "y" -> 1.0, "z" -> 1.0), 1.0),
          Equation(Map("y" -> 1.0, "z" -> 1.0), 0.0)
        )
      ),
      Map("x" -> 1.0),
      undetermined = Set("y", "z")
    )

  // solve: the Solution result

  test("Solution: isUnique only when every variable is determined"):
    val square = solve(
      Seq(
        Equation(Map("x" -> 1.0, "y" -> 1.0), 3.0),
        Equation(Map("x" -> 1.0, "y" -> -1.0), -1.0)
      )
    )
    assertEquals(square.map(_.isUnique), Some(true))
    val open = solve(
      Seq(Equation.fixed("a", 0.0).plus("b", -1.0), Equation.fixed("c", 5.0))
    )
    assertEquals(open.map(_.isUnique), Some(false))

  test("Solution: get is Some only for determined variables"):
    val solution = solve(
      Seq(Equation.fixed("a", 0.0).plus("b", -1.0), Equation.fixed("c", 5.0))
    ).get
    assertEquals(solution.get("c"), Some(5.0))
    assertEquals(solution.get("a"), None)
    assertEquals(solution.get("missing"), None)

  test("Solution: apply explains why a value is missing"):
    val solution = solve(
      Seq(Equation.fixed("a", 0.0).plus("b", -1.0), Equation.fixed("c", 5.0))
    ).get
    assertEquals(solution("c"), 5.0)
    val undetermined =
      intercept[java.util.NoSuchElementException](solution("a"))
    assertEquals(undetermined.getMessage, "a has no single value")
    val unknown = intercept[java.util.NoSuchElementException](solution("TYPO"))
    assertEquals(unknown.getMessage, "TYPO is not in any equation")

  // Equation builders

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

  // Number types: Double with a tolerance, Rational exact

  test("ZeroTest: Double treats rounding noise as 0, Rational is exact"):
    assert(summon[ZeroTest[Double]].isZero(1e-12))
    assert(!summon[ZeroTest[Double]].isZero(1e-6))
    assert(!summon[ZeroTest[Rational]].isZero(Rational(1, BigInt(10).pow(30))))
    assert(summon[ZeroTest[Rational]].isZero(Rational.zero))

  test("Rational: answers are exact fractions"):
    // 3x = 1, x + 3y = 2
    val solution = solve(
      Seq(
        Equation(Map("x" -> Rational(3)), Rational(1)),
        Equation(Map("x" -> Rational(1), "y" -> Rational(3)), Rational(2))
      )
    )
    assertEquals(
      solution,
      Some(
        Solution(Map("x" -> Rational(1, 3), "y" -> Rational(5, 9)), Set.empty)
      )
    )

  test("Rational: exact where Double loses digits"):
    // x + y = 2·10^17, x − y = 2, so x = 10^17 + 1, which Double can't hold
    val big = BigInt(10).pow(17)
    val exact = solve(
      Seq(
        Equation.fixed("x", Rational(2 * big)).plus("y", Rational(1)),
        Equation.fixed("x", Rational(2)).plus("y", Rational(-1))
      )
    )
    assertEquals(exact.map(_("x")), Some(Rational(big + 1)))
    assertEquals(exact.map(_("y")), Some(Rational(big - 1)))

    val rounded = solve(
      Seq(
        Equation.fixed("x", 2e17).plus("y", 1.0),
        Equation.fixed("x", 2.0).plus("y", -1.0)
      )
    )
    assertNotEquals(
      rounded.map(x => BigDecimal(x("x"))),
      Some(BigDecimal(big + 1))
    )

  test("Rational: free variables are left out, like with Double"):
    val solution = solve(
      Seq(
        Equation.fixed("a", Rational.zero).plus("b", Rational(-1)),
        Equation.fixed("c", Rational(5, 2))
      )
    )
    assertEquals(
      solution,
      Some(Solution(Map("c" -> Rational(5, 2)), Set("a", "b")))
    )

  test("Rational: contradiction gives None"):
    assertEquals(
      solve(
        Seq(Equation.fixed("x", Rational(1)), Equation.fixed("x", Rational(2)))
      ),
      None
    )

  test("Rational: solveMatrix with exact rows"):
    val rows = Vector(
      Array(Rational(1), Rational(2), Rational(5)),
      Array(Rational(3), Rational(4), Rational(11))
    )
    assertEquals(solveMatrix(rows), Some(Vector(Rational(1), Rational(2))))

  // Whole-number answers: Rational only

  test("wholeValues: every determined value is whole"):
    // x + y = 7, x − y = 1
    val solution = solve(
      Seq(
        Equation.fixed("x", Rational(7)).plus("y", Rational(1)),
        Equation.fixed("x", Rational(1)).plus("y", Rational(-1))
      )
    )
    assertEquals(
      solution.flatMap(_.wholeValues),
      Some(Map("x" -> BigInt(4), "y" -> BigInt(3)))
    )

  test("wholeValues: one fraction gives None"):
    // x + y = 2, x − y = 1, so x = 3/2
    val solution = solve(
      Seq(
        Equation.fixed("x", Rational(2)).plus("y", Rational(1)),
        Equation.fixed("x", Rational(1)).plus("y", Rational(-1))
      )
    )
    assertEquals(solution.flatMap(_.wholeValues), None)

  test("wholeValues: undetermined variables are ignored"):
    // a − b = 0 (undetermined), c = 5
    val solution = solve(
      Seq(
        Equation.fixed("a", Rational.zero).plus("b", Rational(-1)),
        Equation.fixed("c", Rational(5))
      )
    )
    assertEquals(
      solution.flatMap(_.wholeValues),
      Some(Map("c" -> BigInt(5)))
    )

  test("whole: Some if whole, None if a fraction or undetermined"):
    // c = 5, d = 1/2, a − b = 0
    val solution = solve(
      Seq(
        Equation.fixed("c", Rational(5)),
        Equation.fixed("d", Rational(1, 2)),
        Equation.fixed("a", Rational.zero).plus("b", Rational(-1))
      )
    ).get
    assertEquals(solution.whole("c"), Some(BigInt(5)))
    assertEquals(solution.whole("d"), None)
    assertEquals(solution.whole("a"), None)
    assertEquals(solution.whole("missing"), None)

  test("whole and wholeValues do not compile for Double solutions"):
    val errors = compileErrors(
      """LinearSystem.solve(Seq(LinearSystem.Equation.fixed("x", 1.0))).map(_.wholeValues)"""
    )
    assert(errors.contains("Rational"), errors)

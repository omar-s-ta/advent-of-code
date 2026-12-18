class RationalSuite extends munit.FunSuite:

  test("reduces to lowest terms"):
    assertEquals(Rational(2, 4), Rational(1, 2))
    assertEquals(Rational(6, 3), Rational(2))
    assertEquals(Rational(0, 5), Rational.zero)

  test("keeps the sign in the numerator"):
    assertEquals(Rational(1, -2).toString, "-1/2")
    assertEquals(Rational(-3, -6), Rational(1, 2))
    assertEquals(Rational(1, -2).signum, -1)
    assertEquals(Rational.zero.signum, 0)
    assertEquals(Rational(3, 4).signum, 1)

  test("arithmetic"):
    assertEquals(Rational(1, 3) + Rational(1, 6), Rational(1, 2))
    assertEquals(Rational(1, 2) - Rational(3, 4), Rational(-1, 4))
    assertEquals(Rational(2, 3) * Rational(9, 4), Rational(3, 2))
    assertEquals(Rational(1, 2) / Rational(1, 4), Rational(2))
    assertEquals(-Rational(1, 2), Rational(-1, 2))
    assertEquals(Rational(-5, 3).abs, Rational(5, 3))

  test("large values stay exact"):
    val a = BigInt("123456789012345678")
    val b = BigInt("987654321098765432")
    assertEquals(Rational(a) * Rational(b), Rational(a * b))
    assertEquals((Rational(a) / Rational(b)) * Rational(b), Rational(a))

  test("zero denominator and division by zero throw"):
    intercept[ArithmeticException](Rational(1, 0))
    intercept[ArithmeticException](Rational(1) / Rational.zero)

  test("ordering"):
    assert(Rational(1, 3) < Rational(1, 2))
    assert(Rational(-1, 2) < Rational(-1, 3))
    assertEquals(
      Seq(Rational(1, 2), Rational(-1, 3), Rational(1, 6)).sorted,
      Seq(Rational(-1, 3), Rational(1, 6), Rational(1, 2))
    )
    assertEquals(Seq(Rational(1, 2), Rational(2, 3)).max, Rational(2, 3))

  test("Fractional: sum and parseString"):
    assertEquals(
      Seq(Rational(1, 2), Rational(1, 3), Rational(1, 6)).sum,
      Rational.one
    )
    val fractional = summon[Fractional[Rational]]
    assertEquals(fractional.parseString("3/-6"), Some(Rational(-1, 2)))
    assertEquals(fractional.parseString("7"), Some(Rational(7)))
    assertEquals(fractional.parseString("1/0"), None)
    assertEquals(fractional.parseString("abc"), None)

  test("isWhole, isZero, toString"):
    assert(Rational(4, 2).isWhole)
    assert(!Rational(1, 2).isWhole)
    assert(Rational(0, 7).isZero)
    assertEquals(Rational(4, 2).toString, "2")
    assertEquals(Rational(-2, 6).toString, "-1/3")

  test("toWhole: Some for whole numbers, None for fractions"):
    assertEquals(Rational(6, 3).toWhole, Some(BigInt(2)))
    assertEquals(Rational(-8, 4).toWhole, Some(BigInt(-2)))
    assertEquals(Rational.zero.toWhole, Some(BigInt(0)))
    assertEquals(Rational(1, 2).toWhole, None)

  test("toDouble works when numerator and denominator are huge"):
    val huge = BigInt(10).pow(400)
    assertEqualsDouble(Rational(huge, huge * 3).toDouble, 1.0 / 3, 1e-15)

  test("equal values are the same Map key"):
    val counts = Map(Rational(1, 2) -> "half")
    assertEquals(counts.get(Rational(2, 4)), Some("half"))

class MonoidSuite extends munit.FunSuite:
  import Monoid.*

  private def checkMonoidLaws[A: Monoid](samples: Seq[A]): Unit =
    val z = Monoid[A].empty
    for x <- samples do
      assertEquals(z |+| x, x)
      assertEquals(x |+| z, x)
    for x <- samples; y <- samples; w <- samples do
      assertEquals((x |+| y) |+| w, x |+| (y |+| w))

  private def checkSemigroupLaw[A: Semigroup](samples: Seq[A]): Unit =
    for x <- samples; y <- samples; w <- samples do
      assertEquals((x |+| y) |+| w, x |+| (y |+| w))

  test("laws hold across numbers, Rational, NonNegative, String, Vector, Set"):
    checkMonoidLaws(Seq(-3, 0, 5, 12))
    checkMonoidLaws(Seq(Rational(0), Rational(1, 3), Rational(-2, 5)))
    checkMonoidLaws(Seq(NonNegative(0L), NonNegative(4L), NonNegative(9L)))
    checkMonoidLaws(Seq("", "ab", "cd"))
    checkMonoidLaws(Seq(Vector.empty[Int], Vector(1, 2), Vector(3)))
    checkMonoidLaws(Seq(Set.empty[Int], Set(1, 2), Set(2, 3)))

  test("Map monoid preserves left-to-right order regardless of map sizes"):
    // a.size (1) < b.size (2): non-commutative String and Vector must still run a |+| b
    val small = Map("k" -> "hello")
    val big = Map("k" -> "world", "other" -> "!")
    assertEquals(small |+| big, Map("k" -> "helloworld", "other" -> "!"))
    assertEquals(big |+| small, Map("k" -> "worldhello", "other" -> "!"))

    checkMonoidLaws(
      Seq(
        Map.empty[String, String],
        Map("k" -> "A"),
        Map("k" -> "B", "p" -> "1"),
        Map("k" -> "C", "q" -> "2", "r" -> "3")
      )
    )

  test("nested Map[K1, Map[K2, V]] merges at every depth"):
    val a = Map("r1" -> Map("c1" -> 2, "c2" -> 5))
    val b = Map("r1" -> Map("c2" -> 3, "c3" -> 1), "r2" -> Map("c1" -> 9))
    assertEquals(
      a |+| b,
      Map(
        "r1" -> Map("c1" -> 2, "c2" -> 8, "c3" -> 1),
        "r2" -> Map("c1" -> 9)
      )
    )

  test(
    "Option lifts non-monoid Semigroups (min, max, first, last) into Monoids"
  ):
    checkSemigroupLaw(Seq(BigInt(-10), BigInt(0), BigInt(42)))(using
      Semigroup.max
    )
    checkSemigroupLaw(Seq("a", "b", "c"))(using Semigroup.first)
    checkSemigroupLaw(Seq("a", "b", "c"))(using Semigroup.last)

    locally:
      given Semigroup[BigInt] = Semigroup.min
      val items =
        Vector(Option(BigInt(9)), None, Option(BigInt(3)), Option(BigInt(7)))
      assertEquals(items.combineAll, Some(BigInt(3)))
      assertEquals(Vector.empty[Option[BigInt]].combineAll, None)

    locally:
      given Semigroup[String] = Semigroup.first
      assertEquals(
        Map("k" -> "old") |+| Map("k" -> "new", "x" -> "1"),
        Map("k" -> "old", "x" -> "1")
      )

    locally:
      given Semigroup[String] = Semigroup.last
      assertEquals(
        Map("k" -> "old") |+| Map("k" -> "new", "x" -> "1"),
        Map("k" -> "new", "x" -> "1")
      )

  test("2-tuples and 3-tuples work as both Monoid and Semigroup"):
    checkMonoidLaws(Seq((0, ""), (2, "a"), (-1, "bc")))
    checkMonoidLaws(Seq((0, "", Set.empty[Int]), (1, "x", Set(1, 2))))

    given Semigroup[BigInt] = Semigroup.max
    assertEquals(
      (2, BigInt(5)) |+| (3, BigInt(1)),
      (5, BigInt(5))
    )
    assertEquals(
      (2, BigInt(5), "a") |+| (3, BigInt(9), "b"),
      (5, BigInt(9), "ab")
    )

  test(
    "combineAll, combineAllOption, and foldMap work on single-pass Iterators"
  ):
    assertEquals(Iterator.empty[Int].combineAll, 0)
    assertEquals(Iterator(1, 2, 3, 4).combineAll, 10)
    assertEquals(Iterator.empty[Int].combineAllOption, None)
    assertEquals(Iterator(1, 2, 3, 4).combineAllOption, Some(10))

    // single-pass multi-metric fold via tuple Monoid
    val stats =
      Vector("aa", "bbb", "c").iterator.foldMap(s => (1, s.length, Set(s.head)))
    assertEquals(stats, (3, 6, Set('a', 'b', 'c')))

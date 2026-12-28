class DisjointSetSuite extends munit.FunSuite:

  private def reference(n: Int, edges: Seq[(Int, Int)]): Seq[Set[Int]] =
    val adj = edges.flatMap((a, b) => Seq(a -> b, b -> a)).groupMap(_._1)(_._2)
    Search.components(0 until n)(adj.getOrElse(_, Nil))

  test("Ints and Mutable agree with Search.components on random graphs"):
    val rnd = scala.util.Random(7)
    for _ <- 1 to 300 do
      val n = 1 + rnd.nextInt(30)
      val edges = Seq.fill(rnd.nextInt(2 * n))((rnd.nextInt(n), rnd.nextInt(n)))
      val expected = reference(n, edges)
      val ints = DisjointSet.Ints(n)
      edges.foreach(ints.union)
      val m = DisjointSet.Mutable.from(0 until n)
      edges.foreach(m.union)
      assertEquals(ints.components, expected)
      assertEquals(m.components, expected)
      assertEquals(ints.setCount, expected.size)
      assertEquals(m.setCount, expected.size)
      for s <- expected; x <- s do
        assertEquals(ints.setOf(x), s); assertEquals(m.setOf(x), s)
        assertEquals(ints.setSize(x), s.size);
        assertEquals(m.setSize(x), s.size)
        assert(s(m.representative(x).get))
      for a <- 0 until n; b <- 0 until n do
        assertEquals(m.connected(a, b), ints.connected(a, b))

  test("union returns false when already connected: a cycle"):
    val ds = DisjointSet.Ints(5)
    assert(ds.union(0, 1)); assert(ds.union(3, 4)); assert(ds.union(1, 4))
    assert(!ds.union(0, 3))
    assert(!ds.union(2, 2))
    assertEquals(ds.components, Seq(Set(0, 1, 3, 4), Set(2)))
    assertEquals(ds.toString, "DisjointSet.Ints({0, 1, 3, 4}, {2})")
    val m = DisjointSet.Mutable("a", "b")
    assert(m.union("a", "b")); assert(!m.union("b", "a"))

  test("Ints: components ordered by smallest id, without sorting"):
    val ds = DisjointSet.Ints(6)
    ds.union(5, 1); ds.union(4, 0); ds.union(3, 2)
    assertEquals(ds.components, Seq(Set(0, 4), Set(1, 5), Set(2, 3)))

  test("Ints: contains never throws; bad ids throw; add() grows"):
    val ds = DisjointSet.Ints(2)
    assert(ds.contains(1)); assert(!ds.contains(2)); assert(!ds.contains(-1))
    intercept[IndexOutOfBoundsException](ds.find(2))
    intercept[IndexOutOfBoundsException](ds.union(-1, 0))
    intercept[IllegalArgumentException](DisjointSet.Ints(-1))
    assertEquals((1 to 20).map(_ => ds.add()).last, 21)
    assertEquals(ds.size, 22)
    assert(ds.union(0, 21))
    assertEquals(DisjointSet.Ints(0).components, Seq.empty)

  test("Mutable: union auto-adds; absent elements don't throw"):
    val m = DisjointSet.Mutable.empty[Position]
    assert(m.union(Position(0, 0), Position(0, 1)))
    assertEquals(m.size, 2)
    assert(!m.add(Position(0, 0)))
    assert(m.add(Position(5, 5)))
    assert(m.contains(Position(5, 5)))
    assert(!m.connected(Position(9, 9), Position(9, 9)))
    assertEquals(m.representative(Position(9, 9)), None)
    assertEquals(m.setSize(Position(9, 9)), 0)
    assertEquals(m.setOf(Position(9, 9)), Set.empty[Position])

  test("Mutable: components and elements follow insertion order"):
    val m = DisjointSet.Mutable.fromPairs(Seq("c" -> "d", "a" -> "b"), Seq("e"))
    assertEquals(m.elements.toList, List("e", "c", "d", "a", "b"))
    assertEquals(m.components, Seq(Set("e"), Set("c", "d"), Set("a", "b")))
    assertEquals(m.toString, "DisjointSet.Mutable({e}, {c, d}, {a, b})")
    m.union("b", "e")
    assertEquals(m.toString, "DisjointSet.Mutable({e, a, b}, {c, d})")

  test("copy is independent, and grows past its trimmed arrays"):
    val m = DisjointSet.Mutable(1, 2, 3)
    val c = m.copy()
    m.union(1, 2)
    c.union(9, 10)
    assert(m.connected(1, 2)); assert(!c.connected(1, 2))
    assert(c.connected(9, 10)); assert(!m.contains(9))
    val i = DisjointSet.Ints(3); val ic = i.copy(); i.union(0, 1)
    assert(!ic.connected(0, 1)); ic.add(); assert(ic.union(2, 3))

  test("1M-long chain: no stack overflow"):
    val n = 1_000_000
    val ds = DisjointSet.Ints(n)
    for i <- 1 until n do ds.union(i - 1, i)
    assertEquals(ds.setCount, 1)
    assertEquals(ds.setSize(0), n)

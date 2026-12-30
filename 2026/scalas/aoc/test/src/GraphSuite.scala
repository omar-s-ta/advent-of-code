class GraphSuite extends munit.FunSuite:
  import Graph.*

  // a → b → c, a → c, d → c
  val directed: Directed[String, Unit] = Graph.directed(
    Seq(Edge("a", "b"), Edge("b", "c"), Edge("a", "c"), Edge("d", "c"))
  )

  // a -1- b -2- c
  val weighted: Undirected[String, Int] = Graph.undirected(
    Seq(Edge("a", "b", 1), Edge("b", "c", 2))
  )

  // 0 → 1 → 2, 2 → 0
  val matrix: Directed[Int, Unit] = Graph.directedMatrix(
    Vector(
      Vector(false, true, false),
      Vector(false, false, true),
      Vector(true, false, false)
    )
  )

  def edgeSet[V, W](g: Graph[V, W]): Set[(V, V)] =
    g.edges.map(e => e.from -> e.to).toSet

  def isSymmetric[V, W](g: Graph[V, W]): Boolean =
    g.edges.forall(e => g.hasEdge(e.to, e.from))

  // construction

  test("directed: targets without outgoing edges are vertices"):
    assertEquals(directed.vertices.toSet, Set("a", "b", "c", "d"))
    assertEquals(directed.neighbours("c").toList, Nil)

  test("directed / undirected: isolated vertices"):
    val d = Graph.directed(Seq(Edge("a", "b")), vertices = Seq("x"))
    val u = Graph.undirected(Seq(Edge("a", "b")), vertices = Seq("x"))
    assertEquals(d.vertices.toSet, Set("a", "b", "x"))
    assertEquals(u.vertices.toSet, Set("a", "b", "x"))
    assertEquals(u.degree("x"), 0)

  test("undirected stores both directions"):
    assertEquals(
      edgeSet(weighted),
      Set("a" -> "b", "b" -> "a", "b" -> "c", "c" -> "b")
    )

  test("edges: parallel edges are kept"):
    val g = Graph.directed(Seq(Edge("a", "b", 1), Edge("a", "b", 1)))
    assertEquals(g.edges.size, 2)

  test("distinct: drops identical edges only"):
    val g = Graph.directed(
      Seq(Edge("a", "b", 1), Edge("a", "b", 1), Edge("a", "b", 5)),
      distinct = true
    )
    assertEquals(g.neighbours("a").map(_.weight).toList.sorted, List(1, 5))

  test("distinct: undirected input listing both directions"):
    val es = Seq(Edge("a", "b"), Edge("b", "a"))
    assertEquals(Graph.undirected(es).degree("a"), 2)
    assertEquals(Graph.undirected(es, distinct = true).degree("a"), 1)

  test("edges: weights are preserved"):
    assertEquals(
      weighted.edges.find(e => e.from == "b" && e.to == "c").map(_.weight),
      Some(2)
    )

  test("hasEdge"):
    assert(directed.hasEdge("a", "b"))
    assert(!directed.hasEdge("b", "a"))
    assert(matrix.hasEdge(2, 0))
    assert(!matrix.hasEdge(0, 2))

  // kinds

  test("Directed and Undirected are different types"):
    assert(
      compileErrors("val d: Directed[String, Int] = weighted").contains("Found")
    )
    assert(
      compileErrors("val u: Undirected[String, Unit] = directed")
        .contains("Found")
    )

  test("Undirected cannot be built from arbitrary storage"):
    assert(
      compileErrors("Undirected(directed.storage)")
        .contains("does not take parameters")
    )
    assert(
      compileErrors("weighted.copy(storage = weighted.storage)")
        .contains("cannot be accessed")
    )

  // degrees

  test("Directed degrees"):
    assertEquals(
      directed.outDegrees,
      Map("a" -> 2, "b" -> 1, "c" -> 0, "d" -> 1)
    )
    assertEquals(
      directed.inDegrees,
      Map("a" -> 0, "b" -> 1, "c" -> 3, "d" -> 0)
    )
    assertEquals(directed.inDegree("c"), 3)
    assertEquals(directed.inDegree("missing"), 0)

  test("Directed degrees on matrix storage"):
    assertEquals(matrix.outDegrees, Map(0 -> 1, 1 -> 1, 2 -> 1))
    assertEquals(matrix.inDegrees, Map(0 -> 1, 1 -> 1, 2 -> 1))

  test("Directed: cached inDegrees are per graph"):
    assertEquals(directed.inDegree("c"), 3) // fill the cache
    assertEquals(directed.removeEdge("a", "c").inDegree("c"), 2)

  test("Undirected degrees: in == out == degree"):
    assertEquals(weighted.degree("b"), 2)
    assertEquals(weighted.inDegrees, weighted.outDegrees)

  // Directed operations

  test("Directed.addEdge adds missing vertices"):
    val g = directed.addEdge(Edge("c", "z"))
    assert(g.hasEdge("c", "z"))
    assert(g.vertices.toSet.contains("z"))
    assert(!g.hasEdge("z", "c"))

  test("Directed.addVertex"):
    val g = directed.addVertex("x")
    assertEquals(g.outDegree("x"), 0)
    assertEquals(g.vertices.size, 5)
    assertEquals(directed.addVertex("a"), directed) // already there

  test("Directed.removeEdge removes only that edge"):
    assertEquals(
      edgeSet(directed.removeEdge("a", "b")),
      Set("b" -> "c", "a" -> "c", "d" -> "c")
    )

  test("Directed.removeVertex removes the vertex and its edges"):
    val g = directed.removeVertex("c")
    assertEquals(g.vertices.toSet, Set("a", "b", "d"))
    assertEquals(edgeSet(g), Set("a" -> "b"))
    assertEquals(g.inDegrees, Map("a" -> 0, "b" -> 1, "d" -> 0))

  test("Directed.filterVertices"):
    val g = directed.filterVertices(_ != "c")
    assertEquals(edgeSet(g), Set("a" -> "b"))

  test("Directed.filterEdges keeps vertices"):
    val g = directed.filterEdges(_.to != "c")
    assertEquals(g.vertices.toSet, Set("a", "b", "c", "d"))
    assertEquals(edgeSet(g), Set("a" -> "b"))

  test("Directed.filterEdges removes one of several parallel edges"):
    val g = Graph.directed(Seq(Edge("a", "b", 1), Edge("a", "b", 5)))
    assertEquals(
      g.filterEdges(_.weight != 5).neighbours("a").toList,
      List(Neighbour("b", 1))
    )

  test("Directed.mapWeights receives the full edge"):
    val g = directed.mapWeights(e => s"${e.from}${e.to}")
    assertEquals(g.neighbours("a").map(_.weight).toSet, Set("ab", "ac"))

  test("Directed operations do not change the original"):
    directed.removeVertex("a").addEdge(Edge("x", "y")).filterEdges(_ => false)
    assertEquals(directed.edges.size, 4)

  // Undirected operations

  test("Undirected.addEdge adds both directions"):
    val g = weighted.addEdge(Edge("c", "d", 7))
    assert(g.hasEdge("c", "d") && g.hasEdge("d", "c"))
    assert(isSymmetric(g))

  test("Undirected.removeEdge removes both directions, either order"):
    for (a, b) <- Seq("a" -> "b", "b" -> "a") do
      val g = weighted.removeEdge(a, b)
      assertEquals(edgeSet(g), Set("b" -> "c", "c" -> "b"))
      assert(g.vertices.toSet.contains("a")) // vertices are kept

  test("Undirected.removeVertex"):
    val g = weighted.removeVertex("b")
    assertEquals(g.vertices.toSet, Set("a", "c"))
    assertEquals(g.edges.size, 0)

  test("Undirected.filterEdges is symmetric"):
    // the predicate only accepts a → b, not b → a: the pair is removed
    val g = weighted.filterEdges(_.from == "a")
    assertEquals(g.edges.size, 0)
    val h = weighted.filterEdges(_.weight == 2)
    assertEquals(edgeSet(h), Set("b" -> "c", "c" -> "b"))

  test("Undirected.mapWeights takes the weight only"):
    val g = weighted.mapWeights(_ * 10)
    assertEquals(g.neighbours("c").toList, List(Neighbour("b", 20)))
    assert(
      compileErrors("weighted.mapWeights((e: Edge[String, Int]) => e.from)")
        .contains("Required: Int => String")
    )

  test("Undirected operations return Undirected"):
    val g: Undirected[String, Int] =
      weighted
        .addEdge(Edge("c", "d", 3))
        .addVertex("x")
        .removeEdge("a", "b")
        .removeVertex("x")
        .filterVertices(_ != "a")
        .filterEdges(_ => true)
    assertEquals(g.vertices.toSet, Set("b", "c", "d"))
    assert(isSymmetric(g))

  // matrix storage

  test("directedMatrix neighbours"):
    assertEquals(matrix.neighbours(0).map(_.vertex).toList, List(1))

  test("directedMatrix with weights"):
    val g = Graph.directedMatrix(3)((i, j) => Option.when(j == i + 1)(i * 10))
    assertEquals(g.edges.toList, List(Edge(0, 1, 0), Edge(1, 2, 10)))

  test("directedMatrix rejects non-square input"):
    intercept[IllegalArgumentException]:
      Graph.directedMatrix(Vector(Vector(true, false)))

  test("matrix removeEdge removes one direction in Directed"):
    val g = matrix.removeEdge(0, 1)
    assert(!g.hasEdge(0, 1))
    assertEquals(g.edges.size, 2)

  test("matrix removeVertex keeps other ids stable"):
    val g = matrix.removeVertex(1)
    assertEquals(g.vertices.toList, List(0, 2))
    assertEquals(edgeSet(g), Set(2 -> 0)) // 0 → 1 and 1 → 2 are gone
    assertEquals(g.neighbours(1).toList, Nil)

  test("matrix addEdge replaces the weight (no parallel edges)"):
    val g = Graph
      .directedMatrix(2)((_, _) => None)
      .addEdge(Edge(0, 1, 3))
      .addEdge(Edge(0, 1, 5))
    assertEquals(g.neighbours(0).toList, List(Neighbour(1, 5)))

  test("matrix addEdge rejects ids outside the matrix"):
    intercept[IllegalArgumentException](matrix.addEdge(Edge(0, 9)))

  test("undirectedMatrix mirrors the upper triangle"):
    // lower triangle says 1 → 0 has weight 9; it is ignored
    val g = Graph.undirectedMatrix(2): (i, j) =>
      if i == 0 && j == 1 then Some(4)
      else if i == 1 && j == 0 then Some(9)
      else None
    assertEquals(g.neighbours(1).toList, List(Neighbour(0, 4)))
    assert(isSymmetric(g))

  test("undirectedMatrix from booleans"):
    val g =
      Graph.undirectedMatrix(Vector(Vector(false, true), Vector(false, false)))
    assert(g.hasEdge(0, 1) && g.hasEdge(1, 0))

  test("Undirected on matrix storage stays symmetric"):
    val g = Graph.undirectedMatrix(3)((i, j) => Option.when(i != j)(()))
    val h = g.removeEdge(2, 0).addEdge(Edge(1, 1)).removeVertex(1)
    assert(isSymmetric(h))
    assertEquals(edgeSet(h), Set.empty[(Int, Int)])

  // algorithms

  test("bfs counts hops and ignores weights"):
    assertEquals(weighted.bfs("a"), Map("a" -> 0, "b" -> 1, "c" -> 2))

  test("bfs on matrix storage"):
    assertEquals(matrix.bfs(0), Map(0 -> 0, 1 -> 1, 2 -> 2))

  test("bfs follows only edges that pass keep"):
    // a -1- b -2- c: the weight-2 edge is skipped, so c is unreachable
    assertEquals(weighted.bfs("a", _.weight < 2), Map("a" -> 0, "b" -> 1))

  test("bfs keep sees from, to, and weight"):
    assertEquals(directed.bfs("a", _.to != "b"), Map("a" -> 0, "c" -> 1))
    assertEquals(directed.bfs("a", _.from != "a"), Map("a" -> 0))

  test("bfs keep runs only on edges leaving reached vertices"):
    // a → b → c, a → c, d → c: d is never reached, so d → c is never checked
    val checked = collection.mutable.ListBuffer.empty[Edge[String, Unit]]
    directed.bfs("a", e => { checked += e; true })
    assert(!checked.exists(_.from == "d"))
    assertEquals(checked.size, 3)

  test("bfs maxDepth stops after that many hops"):
    val line = Graph.Implicit[Int, Unit](0 to 9, i => Seq(Neighbour(i + 1, ())))
    assertEquals(line.bfs(0, maxDepth = Some(2)), Map(0 -> 0, 1 -> 1, 2 -> 2))
    assertEquals(line.bfs(0, maxDepth = Some(0)), Map(0 -> 0))

  test("bfs maxDepth and keep together"):
    assertEquals(
      directed.bfs("a", _.to != "c", maxDepth = Some(1)),
      Map("a" -> 0, "b" -> 1)
    )

  test("bfs negative maxDepth is rejected"):
    intercept[IllegalArgumentException](
      directed.bfs("a", maxDepth = Some(-1))
    )

  test("bfs keep on implicit graphs"):
    val line = Graph.Implicit[Int, Unit](0 to 9, i => Seq(Neighbour(i + 1, ())))
    assertEquals(line.bfs(0, _.to <= 3), Map(0 -> 0, 1 -> 1, 2 -> 2, 3 -> 3))

  // dfs

  // reference: the textbook recursive DFS, preorder
  def recursiveDfs[S](start: S)(neighbours: S => Seq[S]): Vector[S] =
    val seen = collection.mutable.LinkedHashSet.empty[S]
    def go(s: S): Unit =
      if seen.add(s) then neighbours(s).foreach(go)
    go(start)
    seen.toVector

  test("dfs goes deep before wide"):
    // 1 → 2 → 3, 2 → 4, 1 → 5
    val tree = Map(1 -> Seq(2, 5), 2 -> Seq(3, 4)).withDefaultValue(Nil)
    assertEquals(Search.dfs(1)(tree), Vector(1, 2, 3, 4, 5))
    // 3 is 2 hops away and 5 only 1, yet dfs finishes 2's subtree first
    assertEquals(Search.bfs(1)(tree)(3), 2)
    assertEquals(Search.bfs(1)(tree)(5), 1)

  test("dfs visit order matches recursive dfs"):
    // shared descendants and a cycle: the cases where a naive stack differs
    val graphs = Seq(
      Map(1 -> Seq(2, 3), 2 -> Seq(3), 3 -> Seq(1)),
      Map(1 -> Seq(2, 3, 4), 2 -> Seq(4, 5), 3 -> Seq(5, 1), 4 -> Seq(3)),
      Map(0 -> Seq(1, 2), 1 -> Seq(2, 0), 2 -> Seq(1))
    ).map(_.withDefaultValue(Nil))
    for g <- graphs do
      val start = g.keys.min
      assertEquals(Search.dfs(start)(g), recursiveDfs(start)(g))

  test("dfs visits each reachable vertex once, even with cycles"):
    val cycle = (i: Int) => Seq((i + 1) % 5, (i + 4) % 5)
    assertEquals(Search.dfs(0)(cycle), Vector(0, 1, 2, 3, 4))

  test("dfs on a 100k-deep chain: no stack overflow"):
    val n = 100_000
    val order = Search.dfs(0)(i => if i < n then Seq(i + 1) else Nil)
    assertEquals(order.size, n + 1)
    assertEquals(order.last, n)

  test("dfsFrom: later starts continue, already-seen starts are skipped"):
    // 1 → 2, 3 → 4
    val g = Map(1 -> Seq(2), 3 -> Seq(4)).withDefaultValue(Nil)
    assertEquals(Search.dfsFrom(Seq(1, 2, 3))(g), Vector(1, 2, 3, 4))

  test("Graph.dfs: order, unreachable vertices omitted"):
    // a → b → c, a → c, d → c: d is never reached from a
    assertEquals(directed.dfs("a"), Vector("a", "b", "c"))
    assertEquals(matrix.dfs(0), Vector(0, 1, 2))
    assertEquals(weighted.dfs("c"), Vector("c", "b", "a"))

  test("Graph.dfs keep: stop at a base case"):
    // 0 → 1 → … → 9: stop expanding at 3, but 3 itself is visited
    val line = Graph.Implicit[Int, Unit](0 to 9, i => Seq(Neighbour(i + 1, ())))
    assertEquals(line.dfs(0, e => e.from != 3), Vector(0, 1, 2, 3))
    assertEquals(line.dfs(0, e => e.to != 3), Vector(0, 1, 2))

  // multiple starts

  test("bfsFrom: distance to the nearest start"):
    // 0 → 1 → … → 9
    val line = Graph.Implicit[Int, Unit](
      0 to 9,
      i => if i < 9 then Seq(Neighbour(i + 1, ())) else Nil
    )
    val d = line.bfsFrom(Seq(0, 5))
    assertEquals(d(4), 4)
    assertEquals(d(6), 1)
    assertEquals(d(5), 0)
    assertEquals(d(9), 4)

  test("bfsFrom: keep and maxDepth"):
    val line = Graph.Implicit[Int, Unit](
      0 to 9,
      i => if i < 9 then Seq(Neighbour(i + 1, ())) else Nil
    )
    assertEquals(
      line.bfsFrom(Seq(0, 5), maxDepth = Some(1)).keySet,
      Set(0, 1, 5, 6)
    )
    assertEquals(
      line.bfsFrom(Seq(0, 5), _.to != 6).keySet,
      Set(0, 1, 2, 3, 4, 5)
    )

  test("bfsFrom: no starts, no result"):
    assertEquals(directed.bfsFrom(Nil), Map.empty[String, Int])

  test("dfsFrom: later starts continue the search"):
    // a → b → c, a → c, d → c
    assertEquals(directed.dfsFrom(Seq("d", "a")), Vector("d", "c", "a", "b"))
    assertEquals(directed.dfsFrom(Seq("a", "b")), Vector("a", "b", "c"))
    assertEquals(
      directed.dfsFrom(Seq("a", "d"), _.to != "c"),
      Vector("a", "b", "d")
    )

  test("Implicit graph"):
    val g = Implicit[Int, Unit](
      0 to 4,
      v => if v < 4 then Seq(Neighbour(v + 1)) else Nil
    )
    assertEquals(g.bfs(0)(4), 4)
    assertEquals(g.inDegrees(0), 0)

  // dijkstra: weights must be NonNegative

  def values[K, W](m: Map[K, NonNegative[W]]): Map[K, W] =
    m.view.mapValues(_.value).toMap

  val nonNegative: Undirected[String, NonNegative[Int]] =
    weighted.mapWeights(NonNegative.unsafe)

  test("NonNegative: literals, runtime values, NaN"):
    assertEquals((NonNegative(3) + NonNegative(4)).value, 7)
    assertEquals(NonNegative.from(-1), None)
    assertEquals(NonNegative.from(Double.NaN), None)
    intercept[IllegalArgumentException](NonNegative.unsafe(-1))

  test("NonNegative: negative literal does not compile"):
    assert(compileErrors("NonNegative(-2)").contains("must be non-negative"))
    assert(
      compileErrors("Neighbour.nonNeg(0, -1)").contains("must be non-negative")
    )
    assert(
      compileErrors("Edge.nonNeg(0, 1, -1L)").contains("must be non-negative")
    )

  test("Edge.nonNeg/unsafeNonNeg and Neighbour.nonNeg/unsafeNonNeg"):
    assertEquals(Neighbour.nonNeg("a", 3).weight.value, 3)
    assertEquals(Neighbour.nonNeg("a", 3L).weight.value, 3L)
    assertEquals(Neighbour.nonNeg("a", 0.5).weight.value, 0.5)
    assertEquals(Neighbour.unsafeNonNeg("a", 4).weight.value, 4)
    intercept[IllegalArgumentException](Neighbour.unsafeNonNeg("a", -1))

    assertEquals(Edge.nonNeg("a", "b", 3).weight.value, 3)
    assertEquals(Edge.nonNeg("a", "b", 3L).weight.value, 3L)
    assertEquals(Edge.nonNeg("a", "b", 0.5).weight.value, 0.5)
    assertEquals(Edge.unsafeNonNeg("a", "b", 4).weight.value, 4)
    intercept[IllegalArgumentException](Edge.unsafeNonNeg("a", "b", -1))

  test("dijkstra only exists for NonNegative weights"):
    assert(
      compileErrors("weighted.dijkstra(\"a\")").contains(
        "value dijkstra is not a member"
      )
    )

  test("dijkstra on undirected weighted graph"):
    assertEquals(
      values(nonNegative.dijkstra("a")),
      Map("a" -> 0, "b" -> 1, "c" -> 3)
    )

  test("dijkstra prefers cheaper path over fewer hops"):
    // a → c costs 10 directly, 3 via b
    val g = Graph.directed(
      Seq(
        Edge.nonNeg("a", "c", 10),
        Edge.nonNeg("a", "b", 1),
        Edge.nonNeg("b", "c", 2)
      )
    )
    assertEquals(g.bfs("a")("c"), 1)
    assertEquals(g.dijkstra("a")("c").value, 3)

  // a → c costs 10 directly, 3 via b
  val viaB = Graph.directed(
    Seq(
      Edge.nonNeg("a", "c", 10),
      Edge.nonNeg("a", "b", 1),
      Edge.nonNeg("b", "c", 2)
    )
  )

  test("dijkstra follows only edges that pass keep"):
    assertEquals(
      values(viaB.dijkstra("a", _.to != "b")),
      Map("a" -> 0, "c" -> 10)
    )
    assertEquals(values(viaB.dijkstra("a", _.weight.value < 5))("c"), 3)

  test("aStar follows only edges that pass keep"):
    val zero = (_: String) => NonNegative(0)
    assertEquals(viaB.aStar("a", "c")(zero).map(_.value), Some(3))
    assertEquals(viaB.aStar("a", "c", _.to != "b")(zero).map(_.value), Some(10))
    assertEquals(viaB.aStar("a", "c", _.to != "c")(zero), None)

  test("dijkstraFrom: cost from the cheapest start"):
    // a → c costs 10 directly, 3 via b
    assertEquals(
      values(viaB.dijkstraFrom(Seq("a", "b"))),
      Map("a" -> 0, "b" -> 0, "c" -> 2)
    )
    assertEquals(
      values(viaB.dijkstraFrom(Seq("a", "b"), _.from != "b"))("c"),
      10
    )

  test("aStarFrom: cost from the cheapest start"):
    val zero = (_: String) => NonNegative(0)
    assertEquals(viaB.aStarFrom(Seq("a", "b"), "c")(zero).map(_.value), Some(2))
    assertEquals(
      viaB.aStarFrom(Seq("a", "b"), "c", _.from != "b")(zero).map(_.value),
      Some(10)
    )
    assertEquals(viaB.aStarFrom(Seq("c"), "c")(zero).map(_.value), Some(0))

  test("dijkstra picks the cheapest parallel edge"):
    val g = Graph.directed(
      Seq(Edge.nonNeg("a", "b", 5), Edge.nonNeg("a", "b", 2))
    )
    assertEquals(g.dijkstra("a")("b").value, 2)

  test("dijkstra omits unreachable vertices"):
    assertEquals(
      values(directed.mapWeights(_ => NonNegative(1)).dijkstra("b")),
      Map("b" -> 0, "c" -> 1)
    )

  test("dijkstra on matrix storage"):
    // 0 → 1 (4), 0 → 2 (1), 2 → 1 (1)
    val weights = Map((0, 1) -> 4, (0, 2) -> 1, (2, 1) -> 1)
    val g = Graph.directedMatrix(3)((i, j) =>
      weights.get(i -> j).map(NonNegative.unsafe)
    )
    assertEquals(values(g.dijkstra(0)), Map(0 -> 0, 1 -> 2, 2 -> 1))

  test("dijkstra with Double weights"):
    val g = Graph.directed(
      Seq(Edge.nonNeg("a", "b", 0.5), Edge.nonNeg("b", "c", 0.25))
    )
    assertEquals(g.dijkstra("a")("c").value, 0.75)

  // 3x3 grid, each step costs the digit of the cell entered
  val grid = Vector("131", "912", "111").map(_.map(_.asDigit))
  def inGrid(p: (Int, Int)) =
    grid.indices.contains(p(0)) && grid(p(0)).indices.contains(p(1))
  def gridNeighbours(
    p: (Int, Int)
  ): Seq[Neighbour[(Int, Int), NonNegative[Int]]] =
    val (r, c) = p
    Seq((r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1))
      .filter(inGrid)
      .map(q => Neighbour.unsafeNonNeg(q, grid(q(0))(q(1))))

  test("Search.dijkstra without a graph: grid"):
    // right, down, down, right: 3 + 1 + 1 + 1 (the start cell is not counted)
    assertEquals(Search.dijkstra((0, 0))(gridNeighbours)((2, 2)).value, 6)

  test("Search.dijkstraFrom: multiple starts"):
    val g = Graph.directed(
      Seq(Edge.nonNeg("a", "b", 5), Edge.nonNeg("c", "b", 1))
    )
    assertEquals(Search.dijkstraFrom(Seq("a", "c"))(g.neighbours)("b").value, 1)

  // aStar

  def manhattan(goal: (Int, Int))(p: (Int, Int)): NonNegative[Int] =
    NonNegative.unsafe((goal(0) - p(0)).abs + (goal(1) - p(1)).abs)

  test("aStar matches dijkstra on the grid"):
    val goal = (2, 2)
    assertEquals(
      Search.aStar((0, 0))(_ == goal, manhattan(goal))(gridNeighbours),
      Some(Search.dijkstra((0, 0))(gridNeighbours)(goal))
    )

  test("aStar with zero heuristic behaves like dijkstra"):
    assertEquals(
      Search
        .aStar((0, 0))(_ == (2, 2), _ => NonNegative(0))(gridNeighbours)
        .map(_.value),
      Some(6)
    )

  test("aStar with a goal predicate: any cell in the last row"):
    // down: 9 + 1 = 10; right, down, down: 3 + 1 + 1 = 5
    val rowsLeft = (p: (Int, Int)) => NonNegative.unsafe(2 - p(0))
    assertEquals(
      Search.aStar((0, 0))(_(0) == 2, rowsLeft)(gridNeighbours).map(_.value),
      Some(5)
    )

  test("aStarFrom: multiple starts"):
    val g = Graph.directed(
      Seq(Edge.nonNeg("a", "b", 5), Edge.nonNeg("c", "b", 1))
    )
    assertEquals(
      Search
        .aStarFrom(Seq("a", "c"))(_ == "b", _ => NonNegative(0))(g.neighbours)
        .map(_.value),
      Some(1)
    )

  test("aStar: start is goal"):
    assertEquals(
      nonNegative.aStar("a", "a")(_ => NonNegative(0)).map(_.value),
      Some(0)
    )

  test("aStar: unreachable goal"):
    val g = directed.mapWeights(_ => NonNegative(1))
    assertEquals(g.aStar("c", "a")(_ => NonNegative(0)), None)

  test("aStar: goal is reached through a cheaper, longer path"):
    // a → c costs 10 directly, 3 via b
    val g = Graph.directed(
      Seq(
        Edge.nonNeg("a", "c", 10),
        Edge.nonNeg("a", "b", 1),
        Edge.nonNeg("b", "c", 2)
      )
    )
    assertEquals(g.aStar("a", "c")(_ => NonNegative(0)).map(_.value), Some(3))

  test("aStar on an Undirected graph"):
    assertEquals(
      nonNegative.aStar("a", "c")(_ => NonNegative(0)).map(_.value),
      Some(3)
    )

  test("aStar tie-breaking: open grid expands only the path"):
    // 10x10, every step costs 1: all cells between start and goal tie on
    // priority 18, so without tie-breaking A* may expand most of the square
    val size = 10
    val goal = (size - 1, size - 1)
    var expanded = 0
    def open(p: (Int, Int)): Seq[Neighbour[(Int, Int), NonNegative[Int]]] =
      expanded += 1
      val (r, c) = p
      Seq((r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1))
        .filter((r, c) => r >= 0 && r < size && c >= 0 && c < size)
        .map(q => Neighbour.nonNeg(q, 1))
    assertEquals(
      Search.aStar((0, 0))(_ == goal, manhattan(goal))(open).map(_.value),
      Some(18)
    )
    assertEquals(expanded, 18) // one expansion per step, none off the path

  // conversions

  val ring: Implicit[Int, Unit] =
    Implicit(0 until 4, v => Seq(Neighbour((v + 1) % 4)))

  test("Implicit.toDirected"):
    val g = ring.toDirected
    assertEquals(edgeSet(g), Set(0 -> 1, 1 -> 2, 2 -> 3, 3 -> 0))
    assertEquals(g.removeEdge(3, 0).bfs(3), Map(3 -> 0))

  test("Implicit.toDirectedMatrix"):
    val g = ring.toDirectedMatrix(4)
    assertEquals(edgeSet(g), Set(0 -> 1, 1 -> 2, 2 -> 3, 3 -> 0))
    assert(g.hasEdge(3, 0))

  test("toUndirected: None when asymmetric"):
    assertEquals(ring.toUndirected, None)
    assertEquals(ring.toUndirectedMatrix(4), None)

  test("toUndirected: Some when symmetric"):
    val both = Implicit[Int, Unit](
      0 until 4,
      v => Seq(Neighbour((v + 1) % 4), Neighbour((v + 3) % 4))
    )
    assertEquals(both.toUndirected.map(_.degree(0)), Some(2))
    assertEquals(both.toUndirectedMatrix(4).map(_.degree(0)), Some(2))

  test("toUndirected: weights must match in both directions"):
    val g = Graph.directed(Seq(Edge("a", "b", 1), Edge("b", "a", 2)))
    assertEquals(g.toUndirected, None)

  test("toDirectedMatrix: sparse ids are absent"):
    val g = Implicit[Int, Unit](
      Seq(0, 2),
      v => if v == 0 then Seq(Neighbour(2)) else Nil
    )
    assertEquals(g.toDirectedMatrix(3).vertices.toList, List(0, 2))

  test("Undirected.toDirected keeps both directions"):
    assertEquals(weighted.toDirected.edges.size, 4)

  // conversions reuse storage

  test("Undirected.toUndirected is the same graph"):
    assert(weighted.toUndirected.exists(_ eq weighted))
    assert(weighted.isSymmetric)

  test("Directed.toDirected is the same graph"):
    assert(directed.toDirected eq directed)

  test("toUndirected / toDirected share storage instead of copying"):
    val d = weighted.toDirected
    assert(d.storage eq weighted.storage)
    assert(d.toUndirected.exists(_.storage eq weighted.storage))

  test("isSymmetric on matrix storage"):
    val sym = Graph.directedMatrix(3)((i, j) => Option.when(i != j)(i + j))
    val asym = Graph.directedMatrix(3)((i, j) => Option.when(i != j)(i))
    assert(sym.isSymmetric)
    assert(!asym.isSymmetric)
    assert(sym.toUndirected.exists(_.storage eq sym.storage))

  test("isSymmetric counts parallel edges and self-loops"):
    val twoOne = Graph.directed(
      Seq(Edge("a", "b"), Edge("a", "b"), Edge("b", "a"))
    )
    assert(!twoOne.isSymmetric)
    assert(Graph.directed(Seq(Edge("a", "a"))).isSymmetric)

  // AdjList building

  test("neighbour order follows input order"):
    val g = Graph.directed(
      Seq(Edge("a", "b", 1), Edge("a", "c", 2), Edge("a", "b", 3))
    )
    assertEquals(g.neighbours("a").map(_.weight).toList, List(1, 2, 3))
    assertEquals(
      g.addEdge(Edge("a", "d", 4)).neighbours("a").map(_.weight).toList,
      List(1, 2, 3, 4)
    )

  test("toDirectedMatrix rejects ids outside the matrix"):
    intercept[IllegalArgumentException](ring.toDirectedMatrix(3))

  // uniqueEdges

  def pairs[V, W](es: Iterable[Edge[V, W]]): Set[Set[V]] =
    es.map(e => Set(e.from, e.to)).toSet

  test("uniqueEdges lists each pair once"):
    val es = weighted.uniqueEdges
    assertEquals(es.size, 2)
    assertEquals(pairs(es), Set(Set("a", "b"), Set("b", "c")))
    assertEquals(es.map(_.weight).sorted, Vector(1, 2))

  test("uniqueEdges keeps parallel edges"):
    val g = Graph.undirected(Seq(Edge("a", "b", 1), Edge("a", "b", 5)))
    assertEquals(g.uniqueEdges.map(_.weight).sorted, Vector(1, 5))

  test("uniqueEdges: self-loops once, on list and matrix storage"):
    val list =
      Graph.undirected(Seq(Edge("a", "a"), Edge("a", "a"), Edge("a", "b")))
    assertEquals(list.uniqueEdges.count(e => e.from == e.to), 2)
    assertEquals(list.uniqueEdges.size, 3)
    val matrix =
      Graph.undirectedMatrix(2)((i, j) => Option.when(i == j || i < j)(()))
    assertEquals(matrix.uniqueEdges.size, 3) // 0-0, 1-1, 0-1

  test("uniqueEdges: none for isolated vertices"):
    assertEquals(
      Graph
        .undirected(Seq.empty[Edge[Int, Unit]], vertices = Seq(1))
        .uniqueEdges,
      Vector.empty
    )

  // explore

  // # = wall; moves in 4 directions
  val maze = Vector(
    "..#.",
    ".##.",
    "...."
  )
  def mazeMoves(p: (Int, Int)): Seq[Neighbour[(Int, Int), Unit]] =
    val (r, c) = p
    Seq((r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1))
      .filter((r, c) => maze.indices.contains(r) && maze(r).indices.contains(c))
      .filter((r, c) => maze(r)(c) == '.')
      .map(Neighbour(_))

  test("explore stores every reachable vertex"):
    val g = Graph.explore((0, 0))(mazeMoves)
    assertEquals(g.vertices.size, 9) // all '.' cells are connected
    assertEquals(g.bfs((0, 0))((0, 3)), 7)

  test("explore skips unreachable vertices"):
    val g = Graph.explore(0)(v => if v < 3 then Seq(Neighbour(v + 1)) else Nil)
    assertEquals(g.vertices.toSet, Set(0, 1, 2, 3))
    assert(!g.vertices.toSet.contains(4))

  test("explore terminates on cycles and calls neighbours once per vertex"):
    var calls = 0
    val g = Graph.explore(0): v =>
      calls += 1
      Seq(Neighbour((v + 1) % 5), Neighbour((v + 4) % 5))
    assertEquals(g.vertices.size, 5)
    assertEquals(calls, 5)

  test("exploreFrom: multiple starts"):
    val g = Graph.exploreFrom(Seq(0, 10))(v =>
      if v % 10 < 2 then Seq(Neighbour(v + 1)) else Nil
    )
    assertEquals(g.vertices.toSet, Set(0, 1, 2, 10, 11, 12))

  test("explore then toUndirected: grid moves are symmetric"):
    val g = Graph.explore((0, 0))(mazeMoves)
    assertEquals(g.toUndirected.map(_.uniqueEdges.size), Some(8))

  // self-loops: graph-theory degree on every storage

  test("self-loop counts 2 toward degree, on list and matrix storage"):
    // a has a self-loop and an edge to b
    val list = Graph.undirected(Seq(Edge("a", "a"), Edge("a", "b")))
    val matrix = Graph.undirectedMatrix(2)((i, j) =>
      Option.when(i == 0 && (j == 0 || j == 1))(())
    )
    assertEquals(list.degree("a"), 3)
    assertEquals(matrix.degree(0), 3)
    assertEquals(list.degree("b"), 1)
    assertEquals(matrix.degree(1), 1)

  test("self-loop is stored once on every storage"):
    val list = Graph.undirected(Seq(Edge("a", "a")))
    val matrix = Graph.undirectedMatrix(1)((_, _) => Some(()))
    assertEquals(list.edges.size, 1)
    assertEquals(matrix.edges.size, 1)
    assertEquals(list.addEdge(Edge("b", "b")).neighbours("b").size, 1)

  test("handshake: sum of degrees == 2 * number of edges"):
    val g = Graph.undirected(
      Seq(
        Edge(1, 1),
        Edge(1, 1),
        Edge(1, 2),
        Edge(2, 3),
        Edge(2, 3),
        Edge(3, 3)
      )
    )
    assertEquals(g.vertices.toSeq.map(g.degree).sum, 2 * g.uniqueEdges.size)
    val m =
      Graph.undirectedMatrix(3)((i, j) => Option.when((i + j) % 2 == 0)(()))
    assertEquals(m.vertices.toSeq.map(m.degree).sum, 2 * m.uniqueEdges.size)

  test("removing a self-loop"):
    val g = Graph.undirected(Seq(Edge("a", "a"), Edge("a", "b")))
    assertEquals(g.removeEdge("a", "a").degree("a"), 1)

  test("distinct collapses a repeated self-loop"):
    val g =
      Graph.undirected(Seq(Edge("a", "a"), Edge("a", "a")), distinct = true)
    assertEquals(g.degree("a"), 2)

  // filters share unchanged structure

  test("filterEdges reuses neighbour lists it does not change"):
    val g = Graph.directed((0 until 100).map(i => Edge(i, (i + 1) % 100)))
    val f = g.filterEdges(_.to != 0)
    val before = g.storage.asInstanceOf[AdjList[Int, Unit]].list
    val after = f.storage.asInstanceOf[AdjList[Int, Unit]].list
    assert(after(5) eq before(5)) // untouched list: same instance
    assertEquals(after(99), Vector.empty) // the changed one
    assertEquals(f.edges.size, 99)

  test("filters that keep everything return the same map"):
    val adj = directed.storage.asInstanceOf[AdjList[String, Unit]].list
    val e = directed
      .filterEdges(_ => true)
      .storage
      .asInstanceOf[AdjList[String, Unit]]
    val v = directed
      .filterVertices(_ => true)
      .storage
      .asInstanceOf[AdjList[String, Unit]]
    assert(e.list eq adj)
    assert(v.list eq adj)

  // the Graph factories are the only way in

  test("storage cannot be built or wrapped from outside"):
    assert(
      compileErrors("Graph.AdjList.from(Seq.empty[Edge[Int, Unit]], Nil)")
        .contains("can only be accessed from object Graph")
    )
    assert(
      compileErrors("Graph.AdjMatrix.tabulate(2)((_, _) => None)")
        .contains("can only be accessed from object Graph")
    )
    assert(
      compileErrors("Graph.Directed(directed.storage)")
        .contains("does not take parameters")
    )
    assert(
      compileErrors("directed.copy(storage = directed.storage)")
        .contains("can only be accessed from object Graph")
    )

  test("no custom storage from outside Graph.scala"):
    assert(
      compileErrors(
        "new Graph.Storage[Int, Unit] { def vertices = Nil; def neighbours(v: Int) = Nil; def insertVertex(v: Int) = this; def insertEdge(e: Edge[Int, Unit]) = this; def retainVertices(k: Int => Boolean) = this; def retainEdges(k: Edge[Int, Unit] => Boolean) = this; def mapEdges[W2](f: Edge[Int, Unit] => W2) = ??? }"
      ).contains("Cannot extend sealed trait Storage")
    )

  // Search.reachable / reachableFrom

  test("Search.reachable: start included, cycles terminate"):
    val cycle = (i: Int) => Seq((i + 1) % 5)
    assertEquals(Search.reachable(0)(cycle), Set(0, 1, 2, 3, 4))
    assertEquals(Search.reachable(7)(_ => Nil), Set(7))

  test("Search.reachable agrees with bfs and dfs"):
    val next = (n: Int) => Seq(n + 3, n * 2).filter(_ < 100)
    val r = Search.reachable(1)(next)
    assertEquals(r, Search.bfs(1)(next).keySet)
    assertEquals(r, Search.dfs(1)(next).toSet)

  test("Search.reachableFrom: an Iterator of starts is read once"):
    val next = (i: Int) => if i < 5 then Seq(i + 1) else Nil
    assertEquals(Search.reachableFrom(Iterator(0))(next), (0 to 5).toSet)
    assertEquals(Search.reachableFrom(Iterator(3, 0, 3))(next), (0 to 5).toSet)
    assertEquals(
      Search.reachableFrom(Iterator.empty[Int])(next),
      Set.empty[Int]
    )

  test("Search.reachable on a 100k-long chain: no stack overflow"):
    val n = 100_000
    assertEquals(
      Search.reachable(0)(i => if i < n then Seq(i + 1) else Nil).size,
      n + 1
    )

  // Graph.reachable / reachableFrom

  test("Graph.reachable: follows direction, keep cuts edges"):
    val g = Graph.directed(Seq(Edge("a", "b"), Edge("b", "c"), Edge("d", "a")))
    assertEquals(g.reachable("a"), Set("a", "b", "c"))
    assertEquals(g.reachable("c"), Set("c"))
    assertEquals(g.reachable("a", _.to != "c"), Set("a", "b"))

  test("Graph.reachableFrom: union of starts, matches bfsFrom"):
    val line = Graph.Implicit[Int, Unit](
      0 to 9,
      i => if i < 9 then Seq(Neighbour(i + 1, ())) else Nil
    )
    assertEquals(line.reachableFrom(Seq(7, 4), _.to != 6), Set(4, 5, 7, 8, 9))
    assertEquals(line.reachableFrom(Iterator(2)), line.bfsFrom(Seq(2)).keySet)

  test("Search.components: groups of a symmetric graph, starts read once"):
    val in = (1 to 6).toSet
    assertEquals(
      Search.components(1 to 6)(n => Seq(n - 2, n + 2).filter(in)),
      Seq(Set(1, 3, 5), Set(2, 4, 6))
    )
    assertEquals(
      Search.components(Iterator(1, 1, 2))(_ => Nil),
      Seq(Set(1), Set(2))
    )
    assertEquals(Search.components(Iterator.empty[Int])(_ => Nil), Seq.empty)

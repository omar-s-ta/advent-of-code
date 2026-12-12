class GraphSuite extends munit.FunSuite:
  // a → b → c, a → c, d → c
  val directed: Graph.AdjList[String, Unit] = Graph.fromEdges(
    Seq(Edge("a", "b"), Edge("b", "c"), Edge("a", "c"), Edge("d", "c"))
  )

  // a -1- b -2- c (undirected)
  val weighted: Graph.AdjList[String, Int] = Graph.fromEdges(
    Seq(Edge("a", "b", 1), Edge("b", "c", 2)),
    directed = false
  )

  // 0 → 1 → 2, 2 → 0
  val matrix: Graph.AdjMatrix[Unit] = Graph.AdjMatrix.unweighted(
    Vector(
      Vector(false, true, false),
      Vector(false, false, true),
      Vector(true, false, false)
    )
  )

  def edgeSet[V, W](g: Graph[V, W]): Set[(V, V)] =
    g.edges.map(e => e.from -> e.to).toSet

  // construction

  test("fromEdges: sinks are vertices"):
    assertEquals(directed.vertices.toSet, Set("a", "b", "c", "d"))
    assertEquals(directed.neighbours("c").toList, Nil)

  test("fromEdges: undirected stores both directions"):
    assertEquals(
      edgeSet(weighted),
      Set("a" -> "b", "b" -> "a", "b" -> "c", "c" -> "b")
    )

  test("edges: parallel edges are kept"):
    val g = Graph.fromEdges(Seq(Edge("a", "b", 1), Edge("a", "b", 1)))
    assertEquals(g.edges.size, 2)

  test("fromEdges distinct: input listing both directions"):
    val es = Seq(Edge("a", "b"), Edge("b", "a"))
    val dup = Graph.fromEdges(es, directed = false)
    val dedup = Graph.fromEdges(es, directed = false, distinct = true)
    assertEquals(dup.outDegree("a"), 2)
    assertEquals(dedup.outDegree("a"), 1)
    assertEquals(dedup.edges.size, 2)

  test("fromEdges distinct: keeps parallel edges with different weights"):
    val g = Graph.fromEdges(
      Seq(Edge("a", "b", 1), Edge("a", "b", 1), Edge("a", "b", 5)),
      distinct = true
    )
    assertEquals(g.neighbours("a").map(_.weight).toList.sorted, List(1, 5))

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

  // degrees

  test("outDegree / inDegree on AdjList"):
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

  test("outDegree / inDegree on AdjMatrix"):
    assertEquals(matrix.outDegrees, Map(0 -> 1, 1 -> 1, 2 -> 1))
    assertEquals(matrix.inDegrees, Map(0 -> 1, 1 -> 1, 2 -> 1))

  test("degrees on a view use the trait defaults"):
    val view = directed.withoutEdge("a", "c")
    assertEquals(view.inDegree("c"), 2)
    assertEquals(view.outDegree("a"), 1)

  test("undirected: inDegree == outDegree"):
    weighted.vertices.foreach: v =>
      assertEquals(weighted.inDegree(v), weighted.outDegree(v), v)

  // views

  test("withoutEdge removes only that edge"):
    assertEquals(
      edgeSet(directed.withoutEdge("a", "b")),
      Set("b" -> "c", "a" -> "c", "d" -> "c")
    )

  test("filterEdges keeps vertices that lose all edges"):
    val g = directed.filterEdges(_.to != "c")
    assertEquals(g.vertices.toSet, Set("a", "b", "c", "d"))
    assertEquals(edgeSet(g), Set("a" -> "b"))

  test("withoutVertices removes the vertex and its edges"):
    val g = directed.withoutVertices(Set("c"))
    assertEquals(g.vertices.toSet, Set("a", "b", "d"))
    assertEquals(edgeSet(g), Set("a" -> "b"))

  test("subgraph does not change the original"):
    directed.subgraph(_ == "a")
    assertEquals(directed.edges.size, 4)

  // AdjList removal

  test("AdjList.removeVertex"):
    val g = directed.removeVertex("c")
    assertEquals(g.vertices.toSet, Set("a", "b", "d"))
    assertEquals(edgeSet(g), Set("a" -> "b"))
    assertEquals(g.inDegrees, Map("a" -> 0, "b" -> 1, "d" -> 0))

  test("AdjList.removeEdge directed"):
    val g = directed.removeEdge("a", "b")
    assertEquals(edgeSet(g), Set("b" -> "c", "a" -> "c", "d" -> "c"))
    assert(g.vertices.toSet.contains("a"))

  test("AdjList.removeEdge undirected"):
    val g = weighted.removeEdge("a", "b", undirected = true)
    assertEquals(edgeSet(g), Set("b" -> "c", "c" -> "b"))

  test("AdjList.removeEdge refreshes cached inDegrees"):
    assertEquals(directed.inDegree("c"), 3) // force the cache
    assertEquals(directed.removeEdge("a", "c").inDegree("c"), 2)

  // AdjMatrix

  test("AdjMatrix.neighbours"):
    assertEquals(matrix.neighbours(0).map(_.vertex).toList, List(1))

  test("AdjMatrix.removeEdge"):
    val g = matrix.removeEdge(0, 1)
    assert(!g.hasEdge(0, 1))
    assertEquals(g.edges.size, 2)

  test("AdjMatrix.removeEdge undirected"):
    val sym = Graph.AdjMatrix.unweighted(
      Vector(Vector(false, true), Vector(true, false))
    )
    assertEquals(sym.removeEdge(0, 1, undirected = true).edges.size, 0)

  test("AdjMatrix.tabulate with weights"):
    val g =
      Graph.AdjMatrix.tabulate(3)((i, j) => Option.when(j == i + 1)(i * 10))
    assertEquals(g.edges.toList, List(Edge(0, 1, 0), Edge(1, 2, 10)))

  test("AdjMatrix.unweighted rejects non-square input"):
    intercept[IllegalArgumentException]:
      Graph.AdjMatrix.unweighted(Vector(Vector(true, false)))

  // algorithms

  test("bfs counts hops and ignores weights"):
    assertEquals(weighted.bfs("a"), Map("a" -> 0, "b" -> 1, "c" -> 2))

  test("bfs on AdjMatrix"):
    assertEquals(matrix.bfs(0), Map(0 -> 0, 1 -> 1, 2 -> 2))

  // dijkstra: weights must be NonNegative

  def values[K, W](m: Map[K, NonNegative[W]]): Map[K, W] =
    m.view.mapValues(_.value).toMap

  val nonNegative: Graph[String, NonNegative[Int]] =
    weighted.mapWeights(e => NonNegative.unsafe(e.weight))

  test("NonNegative: literals, runtime values, NaN"):
    assertEquals((NonNegative(3) + NonNegative(4)).value, 7)
    assertEquals(NonNegative.from(-1), None)
    assertEquals(NonNegative.from(Double.NaN), None)
    intercept[IllegalArgumentException](NonNegative.unsafe(-1))

  test("NonNegative: negative literal does not compile"):
    assert(compileErrors("NonNegative(-2)").contains("must be non-negative"))

  test("dijkstra only exists for NonNegative weights"):
    assert(compileErrors("weighted.dijkstra(\"a\")").contains("value dijkstra is not a member"))

  test("dijkstra on undirected weighted graph"):
    assertEquals(
      values(nonNegative.dijkstra("a")),
      Map("a" -> 0, "b" -> 1, "c" -> 3)
    )

  test("dijkstra prefers cheaper path over fewer hops"):
    // a → c costs 10 directly, 3 via b
    val g = Graph.fromEdges(
      Seq(
        Edge("a", "c", NonNegative(10)),
        Edge("a", "b", NonNegative(1)),
        Edge("b", "c", NonNegative(2))
      )
    )
    assertEquals(g.bfs("a")("c"), 1)
    assertEquals(g.dijkstra("a")("c").value, 3)

  test("dijkstra picks the cheapest parallel edge"):
    val g = Graph.fromEdges(
      Seq(Edge("a", "b", NonNegative(5)), Edge("a", "b", NonNegative(2)))
    )
    assertEquals(g.dijkstra("a")("b").value, 2)

  test("dijkstra omits unreachable vertices"):
    assertEquals(
      values(directed.mapWeights(_ => NonNegative(1)).dijkstra("b")),
      Map("b" -> 0, "c" -> 1)
    )

  test("dijkstra on weighted AdjMatrix"):
    // 0 → 1 (4), 0 → 2 (1), 2 → 1 (1)
    val weights = Map((0, 1) -> 4, (0, 2) -> 1, (2, 1) -> 1)
    val g = Graph.AdjMatrix.tabulate(3)((i, j) =>
      weights.get(i -> j).map(NonNegative.unsafe)
    )
    assertEquals(values(g.dijkstra(0)), Map(0 -> 0, 1 -> 2, 2 -> 1))

  test("dijkstra with Double weights"):
    val g = Graph.fromEdges(
      Seq(Edge("a", "b", NonNegative(0.5)), Edge("b", "c", NonNegative(0.25)))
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
      .map(q => Neighbour(q, NonNegative.unsafe(grid(q(0))(q(1)))))

  test("Search.dijkstra without a graph: grid"):
    // right, down, down, right: 3 + 1 + 1 + 1 (the start cell is not counted)
    assertEquals(Search.dijkstra((0, 0))(gridNeighbours)((2, 2)).value, 6)

  test("Search.dijkstraFrom: multiple starts"):
    val g = Graph.fromEdges(
      Seq(Edge("a", "b", NonNegative(5)), Edge("c", "b", NonNegative(1)))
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
    val g = Graph.fromEdges(
      Seq(Edge("a", "b", NonNegative(5)), Edge("c", "b", NonNegative(1)))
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
    val g = Graph.fromEdges(
      Seq(
        Edge("a", "c", NonNegative(10)),
        Edge("a", "b", NonNegative(1)),
        Edge("b", "c", NonNegative(2))
      )
    )
    assertEquals(g.aStar("a", "c")(_ => NonNegative(0)).map(_.value), Some(3))

  test("aStar on weighted AdjList"):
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
        .map(q => Neighbour(q, NonNegative(1)))
    assertEquals(
      Search.aStar((0, 0))(_ == goal, manhattan(goal))(open).map(_.value),
      Some(18)
    )
    assertEquals(expanded, 18) // one expansion per step, none off the path

  test("mapWeights receives the full edge"):
    val g = weighted.mapWeights(e => s"${e.from}${e.to}:${e.weight * 10}")
    assertEquals(
      g.edges.find(e => e.from == "b" && e.to == "c").map(_.weight),
      Some("bc:20")
    )

  test("Implicit graph"):
    val g = Graph.Implicit[Int, Unit](
      0 to 4,
      v => if v < 4 then Seq(Neighbour(v + 1)) else Nil
    )
    assertEquals(g.bfs(0)(4), 4)
    assertEquals(g.inDegrees(0), 0)

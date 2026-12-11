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

  test("dijkstra on undirected weighted graph"):
    assertEquals(weighted.dijkstra("a"), Map("a" -> 0, "b" -> 1, "c" -> 3))

  test("dijkstra prefers cheaper path over fewer hops"):
    // a → c costs 10 directly, 3 via b
    val g = Graph.fromEdges(
      Seq(Edge("a", "c", 10), Edge("a", "b", 1), Edge("b", "c", 2))
    )
    assertEquals(g.bfs("a")("c"), 1)
    assertEquals(g.dijkstra("a")("c"), 3)

  test("dijkstra picks the cheapest parallel edge"):
    val g = Graph.fromEdges(Seq(Edge("a", "b", 5), Edge("a", "b", 2)))
    assertEquals(g.dijkstra("a")("b"), 2)

  test("dijkstra omits unreachable vertices"):
    assertEquals(directed.mapWeights(_ => 1).dijkstra("b"), Map("b" -> 0, "c" -> 1))

  test("dijkstra on weighted AdjMatrix"):
    // 0 → 1 (4), 0 → 2 (1), 2 → 1 (1)
    val weights = Map((0, 1) -> 4, (0, 2) -> 1, (2, 1) -> 1)
    val g = Graph.AdjMatrix.tabulate(3)((i, j) => weights.get(i -> j))
    assertEquals(g.dijkstra(0), Map(0 -> 0, 1 -> 2, 2 -> 1))

  test("dijkstra with Double weights"):
    val g = Graph.fromEdges(Seq(Edge("a", "b", 0.5), Edge("b", "c", 0.25)))
    assertEquals(g.dijkstra("a")("c"), 0.75)

  test("Search.dijkstra without a graph: grid where each cell costs its digit"):
    val grid = Vector("131", "912", "111").map(_.map(_.asDigit))
    def inGrid(r: Int, c: Int) = grid.indices.contains(r) && grid(r).indices.contains(c)
    val dist = Search.dijkstra((0, 0)): (r, c) =>
      Seq((r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1))
        .filter(inGrid)
        .map(p => Neighbour(p, grid(p(0))(p(1))))
    // right, down, down, right: 3 + 1 + 1 + 1 (the start cell is not counted)
    assertEquals(dist((2, 2)), 6)

  test("Search.dijkstraFrom: multiple starts"):
    val g = Graph.fromEdges(Seq(Edge("a", "b", 5), Edge("c", "b", 1)))
    assertEquals(Search.dijkstraFrom(Seq("a", "c"))(g.neighbours)("b"), 1)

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

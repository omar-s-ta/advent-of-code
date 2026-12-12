final case class Edge[V, W](from: V, to: V, weight: W):
  def reversed: Edge[V, W] = Edge(to, from, weight)

object Edge:
  def apply[V](from: V, to: V): Edge[V, Unit] =
    Edge(from, to, ())

final case class Neighbour[V, W](vertex: V, weight: W):
  def asEdge(from: V): Edge[V, W] =
    Edge(from = from, to = vertex, weight = weight)

object Neighbour:
  def apply[V](v: V): Neighbour[V, Unit] =
    Neighbour(v, ())

trait Graph[V, W]:
  def vertices: Iterable[V]
  def neighbours(v: V): Iterable[Neighbour[V, W]]

  def edges: Iterable[Edge[V, W]] =
    for
      from <- vertices.view
      Neighbour(to, weight) <- neighbours(from)
    yield Edge(from, to, weight)

  def subgraph(keep: V => Boolean): Graph[V, W] =
    Graph.Implicit(
      vertices.filter(keep),
      from =>
        if keep(from) then neighbours(from).filter(n => keep(n.vertex))
        else Iterable.empty
    )

  def filterEdges(keep: Edge[V, W] => Boolean): Graph[V, W] =
    Graph.Implicit(
      vertices,
      from => neighbours(from).filter(n => keep(n.asEdge(from)))
    )

  def withoutVertices(vs: Set[V]): Graph[V, W] =
    subgraph(vertex => !vs.contains(vertex))

  def withoutEdge(from: V, to: V): Graph[V, W] =
    filterEdges(e => !(e.from == from && e.to == to))

  def outDegree(v: V): Int = neighbours(v).size
  def inDegree(v: V): Int = edges.count(_.to == v)

  def outDegrees: Map[V, Int] =
    vertices.iterator.map(v => v -> outDegree(v)).toMap

  def inDegrees: Map[V, Int] =
    val count = edges.groupMapReduce(_.to)(_ => 1)(_ + _)
    vertices.iterator.map(v => v -> count.getOrElse(v, 0)).toMap

  def hasEdge(from: V, to: V): Boolean =
    neighbours(from).exists(_.vertex == to)

  def bfs(start: V): Map[V, Int] =
    Search.bfs(start)(from => neighbours(from).map(_.vertex))

  def mapWeights[W2](f: Edge[V, W] => W2): Graph[V, W2] =
    Graph.Implicit(
      vertices,
      from =>
        neighbours(from).map: n =>
          Neighbour(n.vertex, f(n.asEdge(from)))
    )

object Graph:
  type Unweighted[V] = Graph[V, Unit]

  extension [V, W: Numeric](graph: Graph[V, NonNegative[W]])
    def dijkstra(start: V): Map[V, NonNegative[W]] =
      Search.dijkstra(start)(graph.neighbours)

    def aStar(start: V, goal: V)(
      heuristic: V => NonNegative[W]
    ): Option[NonNegative[W]] =
      Search.aStar(start)(_ == goal, heuristic)(graph.neighbours)

  final case class AdjList[V, W](adj: Map[V, Seq[Neighbour[V, W]]])
      extends Graph[V, W]:
    override def vertices: Iterable[V] = adj.keys
    override def neighbours(v: V): Iterable[Neighbour[V, W]] =
      adj.getOrElse(v, Seq.empty)

    override lazy val inDegrees: Map[V, Int] = super.inDegrees
    override def inDegree(v: V): Int = inDegrees.getOrElse(v, 0)

    def removeVertex(v: V): AdjList[V, W] =
      AdjList((adj - v).view.mapValues(_.filterNot(_.vertex == v)).toMap)

    def removeEdge(from: V, to: V, undirected: Boolean = false): AdjList[V, W] =
      val removed = AdjList(
        adj.updatedWith(from)(_.map(_.filterNot(_.vertex == to)))
      )
      if undirected then removed.removeEdge(to, from) else removed

  final case class AdjMatrix[W](matrix: Vector[Vector[Option[W]]])
      extends Graph[Int, W]:
    override def vertices: Iterable[Int] = matrix.indices
    override def neighbours(v: Int): Iterable[Neighbour[Int, W]] =
      matrix(v).indices.flatMap: to =>
        matrix(v)(to).map(weight => Neighbour(to, weight))

    override def outDegree(v: Int): Int = matrix(v).count(_.isDefined)
    override def inDegree(v: Int): Int = matrix.count(_(v).isDefined)

    override def hasEdge(from: Int, to: Int): Boolean =
      matrix(from)(to).isDefined

    def removeEdge(
      from: Int,
      to: Int,
      undirected: Boolean = false
    ): AdjMatrix[W] =
      val removed = AdjMatrix(
        matrix.updated(from, matrix(from).updated(to, None))
      )
      if undirected then removed.removeEdge(to, from) else removed

  object AdjMatrix:
    def tabulate[W](n: Int)(edge: (Int, Int) => Option[W]): AdjMatrix[W] =
      AdjMatrix(Vector.tabulate(n, n)(edge))

    def unweighted(bools: IndexedSeq[IndexedSeq[Boolean]]): AdjMatrix[Unit] =
      require(
        bools.forall(_.size == bools.size),
        "adjacency matrix must be square"
      )
      tabulate(bools.size)((i, j) => Option.when(bools(i)(j))(()))

  final case class Implicit[V, W](
    vertices: Iterable[V],
    f: V => Iterable[Neighbour[V, W]]
  ) extends Graph[V, W]:
    override def neighbours(v: V): Iterable[Neighbour[V, W]] = f(v)

  def fromEdges[V, W](
    edges: IterableOnce[Edge[V, W]],
    directed: Boolean = true,
    distinct: Boolean = false
  ): AdjList[V, W] =
    val expanded = edges.iterator
      .flatMap(e => if directed then Iterable(e) else Iterable(e, e.reversed))
      .toSeq
    val all = if distinct then expanded.distinct else expanded
    val out = all.groupMap(_.from)(e => Neighbour(e.to, e.weight))
    val sinks =
      all.map(_.to).filterNot(out.contains).map(_ -> Seq.empty[Neighbour[V, W]])
    AdjList(out ++ sinks)

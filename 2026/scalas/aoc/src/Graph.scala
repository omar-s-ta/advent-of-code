import scala.collection.immutable.BitSet
import scala.collection.mutable

final case class Edge[V, W](from: V, to: V, weight: W):
  def reversed: Edge[V, W] = Edge(to, from, weight)
  def neighbour: Neighbour[V, W] = Neighbour(to, weight)

object Edge:
  def apply[V](from: V, to: V): Edge[V, Unit] =
    Edge(from, to, ())

  /** Non-negative literal weight (checked at compile time) for `dijkstra` /
    * `aStar`.
    */
  inline def nonNeg[V](
    from: V,
    to: V,
    inline weight: Int
  ): Edge[V, NonNegative[Int]] =
    Edge(from, to, NonNegative(weight))

  inline def nonNeg[V](
    from: V,
    to: V,
    inline weight: Long
  ): Edge[V, NonNegative[Long]] =
    Edge(from, to, NonNegative(weight))

  inline def nonNeg[V](
    from: V,
    to: V,
    inline weight: Double
  ): Edge[V, NonNegative[Double]] =
    Edge(from, to, NonNegative(weight))

  /** Runtime non-negative weight (throws `IllegalArgumentException` if `< 0`).
    */
  def unsafeNonNeg[V, W: Numeric](
    from: V,
    to: V,
    weight: W
  ): Edge[V, NonNegative[W]] =
    Edge(from, to, NonNegative.unsafe(weight))

final case class Neighbour[V, W](vertex: V, weight: W):
  def edgeFrom(v: V): Edge[V, W] =
    Edge(from = v, to = vertex, weight = weight)

object Neighbour:
  def apply[V](v: V): Neighbour[V, Unit] =
    Neighbour(v, ())

  /** Non-negative literal weight (checked at compile time) for `dijkstra` /
    * `aStar`.
    */
  inline def nonNeg[V](
    vertex: V,
    inline weight: Int
  ): Neighbour[V, NonNegative[Int]] =
    Neighbour(vertex, NonNegative(weight))

  inline def nonNeg[V](
    vertex: V,
    inline weight: Long
  ): Neighbour[V, NonNegative[Long]] =
    Neighbour(vertex, NonNegative(weight))

  inline def nonNeg[V](
    vertex: V,
    inline weight: Double
  ): Neighbour[V, NonNegative[Double]] =
    Neighbour(vertex, NonNegative(weight))

  /** Runtime non-negative weight (throws `IllegalArgumentException` if `< 0`).
    */
  def unsafeNonNeg[V, W: Numeric](
    vertex: V,
    weight: W
  ): Neighbour[V, NonNegative[W]] =
    Neighbour(vertex, NonNegative.unsafe(weight))

/** Reading adjacency: what graphs and their storage have in common. Storages
  * override the defaults with faster versions; `Directed` / `Undirected`
  * forward to their storage.
  */
trait Adjacency[V, W]:
  def vertices: Iterable[V]
  def neighbours(v: V): Iterable[Neighbour[V, W]]

  def hasEdge(from: V, to: V): Boolean =
    neighbours(from).exists(_.vertex == to)

  def outDegree(v: V): Int = neighbours(v).size

  /** Every edge has a reverse with the same weight, counting parallel edges.
    * One pass, one map: +1 for each edge, -1 for its reverse; symmetric iff
    * everything cancels out.
    */
  def isSymmetric: Boolean =
    val balance = mutable.HashMap.empty[Edge[V, W], Int]
    def add(e: Edge[V, W], n: Int): Unit =
      balance.updateWith(e)(c => Some(c.getOrElse(0) + n).filter(_ != 0))
    for
      from <- vertices
      n <- neighbours(from)
    do
      val e = n.edgeFrom(from)
      add(e, 1)
      add(e.reversed, -1)
    balance.isEmpty

/** Read-only view of a graph: queries and algorithms. Every graph is one:
  * `Directed`, `Undirected`, and on-the-fly `Implicit` graphs.
  */
trait Graph[V, W] extends Adjacency[V, W]:

  def edges: Iterable[Edge[V, W]] =
    for
      from <- vertices.view
      Neighbour(to, weight) <- neighbours(from)
    yield Edge(from, to, weight)

  def inDegree(v: V): Int = edges.count(_.to == v)

  def outDegrees: Map[V, Int] =
    vertices.iterator.map(v => v -> outDegree(v)).toMap

  def inDegrees: Map[V, Int] =
    val count = edges.groupMapReduce(_.to)(_ => 1)(_ + _)
    vertices.iterator.map(v => v -> count.getOrElse(v, 0)).toMap

  /** Hops from `start`, at most `maxDepth`, following only edges that pass
    * `keep`. `keep` runs lazily, once per edge leaving a reached vertex;
    * unreached parts of the graph are never touched and no filtered graph is
    * built.
    */
  def bfs(
    start: V,
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W],
    maxDepth: Option[Int] = None
  ): Map[V, Int] =
    Search.bfs(start, maxDepth)(Graph.kept(this, keep)(_).map(_.vertex))

  def bfsFrom(
    starts: IterableOnce[V],
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W],
    maxDepth: Option[Int] = None
  ): Map[V, Int] =
    Search.bfsFrom(starts, maxDepth)(Graph.kept(this, keep)(_).map(_.vertex))

  def dfs(
    start: V,
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W]
  ): Vector[V] =
    Search.dfs(start)(Graph.kept(this, keep)(_).map(_.vertex))

  def dfsFrom(
    starts: IterableOnce[V],
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W]
  ): Vector[V] =
    Search.dfsFrom(starts)(Graph.kept(this, keep)(_).map(_.vertex))

  /** Vertices reachable from `start` (included), following only edges that pass
    * `keep`. Order-free: use `dfs` for visit order, `bfs` for distances.
    */
  def reachable(
    start: V,
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W]
  ): Set[V] =
    Search.reachable(start)(Graph.kept(this, keep)(_).map(_.vertex))

  def reachableFrom(
    starts: IterableOnce[V],
    keep: Edge[V, W] => Boolean = Graph.keepAll[V, W]
  ): Set[V] =
    Search.reachableFrom(starts)(Graph.kept(this, keep)(_).map(_.vertex))

  /** Always valid: every graph is directed adjacency underneath. Stored graphs
    * reuse their storage; on-the-fly graphs are copied into list storage.
    */
  def toDirected: Graph.Directed[V, W] =
    Graph.directed(edges, vertices)

  /** `None` unless the graph already is undirected (see `isSymmetric`). Stored
    * graphs reuse their storage; on-the-fly graphs are copied.
    */
  def toUndirected: Option[Graph.Undirected[V, W]] =
    Option.when(isSymmetric)(
      Graph.Undirected(Graph.AdjList.from(edges, vertices))
    )

object Graph:
  private[Graph] def keepAll[V, W]: Edge[V, W] => Boolean = _ => true

  private def kept[V, W](graph: Graph[V, W], keep: Edge[V, W] => Boolean)(
    from: V
  ): Iterator[Neighbour[V, W]] =
    graph.neighbours(from).iterator.filter(n => keep(n.edgeFrom(from)))

  extension [V, W: Numeric](graph: Graph[V, NonNegative[W]])
    def dijkstra(
      start: V,
      keep: Edge[V, NonNegative[W]] => Boolean = keepAll[V, NonNegative[W]]
    ): Map[V, NonNegative[W]] =
      Search.dijkstra(start)(kept(graph, keep))

    def dijkstraFrom(
      starts: IterableOnce[V],
      keep: Edge[V, NonNegative[W]] => Boolean = keepAll[V, NonNegative[W]]
    ): Map[V, NonNegative[W]] =
      Search.dijkstraFrom(starts)(kept(graph, keep))

    def aStar(
      start: V,
      goal: V,
      keep: Edge[V, NonNegative[W]] => Boolean = keepAll[V, NonNegative[W]]
    )(heuristic: V => NonNegative[W]): Option[NonNegative[W]] =
      Search.aStar(start)(_ == goal, heuristic)(kept(graph, keep))

    def aStarFrom(
      starts: IterableOnce[V],
      goal: V,
      keep: Edge[V, NonNegative[W]] => Boolean = keepAll[V, NonNegative[W]]
    )(heuristic: V => NonNegative[W]): Option[NonNegative[W]] =
      Search.aStarFrom(starts)(_ == goal, heuristic)(kept(graph, keep))

  extension [W](graph: Graph[Int, W])
    /** Vertices must be 0 until size; ids missing from `vertices` are marked
      * absent. Parallel edges collapse: the last one wins.
      */
    def toDirectedMatrix(size: Int): Directed[Int, W] =
      Directed(AdjMatrix.fromEdges(size, graph.edges, graph.vertices))

    def toUndirectedMatrix(size: Int): Option[Undirected[Int, W]] =
      Option.when(graph.isSymmetric)(
        Undirected(AdjMatrix.fromEdges(size, graph.edges, graph.vertices))
      )

  final case class Directed[V, W] private[Graph] (storage: Storage[V, W])
      extends Graph[V, W]:
    override def vertices: Iterable[V] = storage.vertices
    override def neighbours(v: V): Iterable[Neighbour[V, W]] =
      storage.neighbours(v)
    override def hasEdge(from: V, to: V): Boolean = storage.hasEdge(from, to)
    override def outDegree(v: V): Int = storage.outDegree(v)

    // safe to cache: a Directed never changes, operations return a new one
    override lazy val inDegrees: Map[V, Int] = super.inDegrees
    override def inDegree(v: V): Int = inDegrees.getOrElse(v, 0)

    override def isSymmetric: Boolean = storage.isSymmetric
    override def toDirected: Directed[V, W] = this
    // a symmetric storage is exactly what Undirected guarantees: no copy
    override def toUndirected: Option[Undirected[V, W]] =
      Option.when(storage.isSymmetric)(Undirected(storage))

    def addVertex(v: V): Directed[V, W] = Directed(storage.insertVertex(v))
    def addEdge(e: Edge[V, W]): Directed[V, W] = Directed(
      storage.insertEdge(e)
    )

    def removeVertex(v: V): Directed[V, W] = Directed(storage.deleteVertex(v))
    // removes every parallel edge from -> to; use filterEdges to remove one
    def removeEdge(from: V, to: V): Directed[V, W] =
      Directed(storage.deleteEdges(from, to))

    def filterVertices(keep: V => Boolean): Directed[V, W] =
      Directed(storage.retainVertices(keep))
    def filterEdges(keep: Edge[V, W] => Boolean): Directed[V, W] =
      Directed(storage.retainEdges(keep))

    def mapWeights[W2](f: Edge[V, W] => W2): Directed[V, W2] =
      Directed(storage.mapEdges(f))

  /** Symmetric by construction: built only by the `Graph` factories, and every
    * operation writes or removes both directions together.
    */
  final case class Undirected[V, W] private[Graph] (storage: Storage[V, W])
      extends Graph[V, W]:
    override def vertices: Iterable[V] = storage.vertices
    override def neighbours(v: V): Iterable[Neighbour[V, W]] =
      storage.neighbours(v)
    override def hasEdge(from: V, to: V): Boolean = storage.hasEdge(from, to)
    override def outDegree(v: V): Int = storage.outDegree(v)

    def degree(v: V): Int =
      neighbours(v).foldLeft(0)((d, n) => d + (if n.vertex == v then 2 else 1))

    override def inDegree(v: V): Int = outDegree(v)
    override def inDegrees: Map[V, Int] = outDegrees

    override def isSymmetric: Boolean = true
    override def toDirected: Directed[V, W] = Directed(storage)
    override def toUndirected: Option[Undirected[V, W]] = Some(this)

    def uniqueEdges: Vector[Edge[V, W]] =
      val done = mutable.HashSet.empty[V]
      val out = Vector.newBuilder[Edge[V, W]]
      for u <- vertices do
        for n <- neighbours(u) do
          if n.vertex == u || !done(n.vertex) then out += n.edgeFrom(u)
        done += u
      out.result()

    def addVertex(v: V): Undirected[V, W] = Undirected(storage.insertVertex(v))
    def addEdge(e: Edge[V, W]): Undirected[V, W] =
      val withEdge = storage.insertEdge(e)
      Undirected(
        if e.from == e.to then withEdge else withEdge.insertEdge(e.reversed)
      )

    def removeVertex(v: V): Undirected[V, W] =
      Undirected(storage.deleteVertex(v))
    def removeEdge(a: V, b: V): Undirected[V, W] =
      Undirected(storage.deleteEdges(a, b).deleteEdges(b, a))

    def filterVertices(keep: V => Boolean): Undirected[V, W] =
      Undirected(storage.retainVertices(keep))

    def filterEdges(keep: Edge[V, W] => Boolean): Undirected[V, W] =
      Undirected(storage.retainEdges(e => keep(e) && keep(e.reversed)))

    def mapWeights[W2](f: W => W2): Undirected[V, W2] =
      Undirected(storage.mapEdges(e => f(e.weight)))

  final case class Implicit[V, W](
    vertices: Iterable[V],
    f: V => Iterable[Neighbour[V, W]]
  ) extends Graph[V, W]:
    override def neighbours(v: V): Iterable[Neighbour[V, W]] = f(v)

  sealed trait Storage[V, W] extends Adjacency[V, W]:
    def insertVertex(v: V): Storage[V, W]
    def insertEdge(e: Edge[V, W]): Storage[V, W]
    def retainVertices(keep: V => Boolean): Storage[V, W]
    def retainEdges(keep: Edge[V, W] => Boolean): Storage[V, W]
    def mapEdges[W2](f: Edge[V, W] => W2): Storage[V, W2]
    def deleteVertex(v: V): Storage[V, W] = retainVertices(_ != v)
    def deleteEdges(from: V, to: V): Storage[V, W] =
      retainEdges(e => !(e.from == from && e.to == to))

  final case class AdjList[V, W] private[Graph] (
    list: Map[V, Vector[Neighbour[V, W]]]
  ) extends Storage[V, W]:
    override def vertices: Iterable[V] = list.keys
    override def neighbours(v: V): Iterable[Neighbour[V, W]] =
      list.getOrElse(v, Vector.empty)

    override def insertVertex(v: V): AdjList[V, W] =
      if list.contains(v) then this
      else AdjList(list.updated(v, Vector.empty))

    override def insertEdge(e: Edge[V, W]): AdjList[V, W] =
      val withTo = insertVertex(e.to).list
      AdjList(
        withTo.updated(
          e.from,
          withTo.getOrElse(e.from, Vector.empty) :+ e.neighbour
        )
      )

    override def retainVertices(keep: V => Boolean): AdjList[V, W] =
      AdjList(
        list
          .filter((v, _) => keep(v))
          .transform((_, ns) => ns.filter(n => keep(n.vertex)))
      )

    override def retainEdges(keep: Edge[V, W] => Boolean): AdjList[V, W] =
      AdjList(
        list.transform((from, ns) => ns.filter(n => keep(n.edgeFrom(from))))
      )

    override def mapEdges[W2](f: Edge[V, W] => W2): AdjList[V, W2] =
      AdjList(
        list.transform: (from, ns) =>
          ns.map(n => Neighbour(n.vertex, f(n.edgeFrom(from))))
      )

    override def deleteEdges(from: V, to: V): AdjList[V, W] =
      AdjList(list.updatedWith(from)(_.map(_.filterNot(_.vertex == to))))

  object AdjList:
    private[Graph] def from[V, W](
      edges: IterableOnce[Edge[V, W]],
      vertices: IterableOnce[V]
    ): AdjList[V, W] =
      val out = mutable.HashMap.empty[V, mutable.ArrayBuffer[Neighbour[V, W]]]
      def buffer(v: V) = out.getOrElseUpdate(v, mutable.ArrayBuffer.empty)
      edges.iterator.foreach: e =>
        buffer(e.from) += Neighbour(e.to, e.weight)
        buffer(e.to)
      vertices.iterator.foreach(buffer)
      AdjList(out.view.mapValues(Vector.from).toMap)

  final case class AdjMatrix[W] private[Graph] (
    matrix: Vector[Vector[Option[W]]],
    present: BitSet
  ) extends Storage[Int, W]:
    def size: Int = matrix.size

    override def vertices: Iterable[Int] = present
    override def neighbours(v: Int): Iterable[Neighbour[Int, W]] =
      if !present(v) then Vector.empty
      else
        matrix(v).indices.flatMap: to =>
          matrix(v)(to).map(weight => Neighbour(to, weight))

    override def isSymmetric: Boolean =
      (0 until size).forall: i =>
        (i + 1 until size).forall: j =>
          matrix(i)(j) == matrix(j)(i)

    override def hasEdge(from: Int, to: Int): Boolean =
      present(from) && matrix(from)(to).isDefined
    override def outDegree(v: Int): Int =
      if present(v) then matrix(v).count(_.isDefined) else 0

    override def insertVertex(v: Int): AdjMatrix[W] =
      require(matrix.indices.contains(v), s"vertex $v outside 0 until $size")
      AdjMatrix(matrix, present + v)

    override def insertEdge(e: Edge[Int, W]): AdjMatrix[W] =
      val withVertices = insertVertex(e.from).insertVertex(e.to)
      withVertices.set(e.from, e.to, Some(e.weight))

    override def deleteEdges(from: Int, to: Int): AdjMatrix[W] =
      if matrix.indices.contains(from) && matrix.indices.contains(to) then
        set(from, to, None)
      else this

    override def retainVertices(keep: Int => Boolean): AdjMatrix[W] =
      val kept = present.filter(keep)
      AdjMatrix(
        Vector.tabulate(size, size): (i, j) =>
          if kept(i) && kept(j) then matrix(i)(j) else None,
        kept
      )

    override def retainEdges(keep: Edge[Int, W] => Boolean): AdjMatrix[W] =
      AdjMatrix(
        Vector.tabulate(size, size): (i, j) =>
          matrix(i)(j).filter(w => keep(Edge(i, j, w))),
        present
      )

    override def mapEdges[W2](f: Edge[Int, W] => W2): AdjMatrix[W2] =
      AdjMatrix(
        Vector.tabulate(size, size): (i, j) =>
          matrix(i)(j).map(w => f(Edge(i, j, w))),
        present
      )

    private def set(from: Int, to: Int, cell: Option[W]): AdjMatrix[W] =
      AdjMatrix(matrix.updated(from, matrix(from).updated(to, cell)), present)

  object AdjMatrix:
    private[Graph] def fromEdges[W](
      size: Int,
      edges: Iterable[Edge[Int, W]],
      vertices: Iterable[Int]
    ): AdjMatrix[W] =
      val cells = Array.fill(size, size)(Option.empty[W])
      val present = mutable.BitSet.fromSpecific(vertices)
      def check(v: Int) =
        require(v >= 0 && v < size, s"vertex $v outside 0 until $size")
      edges.foreach: e =>
        check(e.from)
        check(e.to)
        cells(e.from)(e.to) = Some(e.weight)
        present += e.from += e.to
      vertices.foreach(check)
      AdjMatrix(cells.iterator.map(_.toVector).toVector, present.toImmutable)

    private[Graph] def tabulate[W](n: Int)(
      edge: (Int, Int) => Option[W]
    ): AdjMatrix[W] =
      AdjMatrix(Vector.tabulate(n, n)(edge), BitSet.fromSpecific(0 until n))

    private[Graph] def square[W](
      cells: IndexedSeq[IndexedSeq[W]]
    ): (Int, Int) => W =
      require(
        cells.forall(_.size == cells.size),
        "adjacency matrix must be square"
      )
      (i, j) => cells(i)(j)

  // Factories

  def directed[V, W](
    edges: IterableOnce[Edge[V, W]],
    vertices: IterableOnce[V] = Nil,
    distinct: Boolean = false
  ): Directed[V, W] =
    val all = edges.iterator.toVector
    Directed(AdjList.from(if distinct then all.distinct else all, vertices))

  def undirected[V, W](
    edges: IterableOnce[Edge[V, W]],
    vertices: IterableOnce[V] = Nil,
    distinct: Boolean = false
  ): Undirected[V, W] =
    val bothWays = edges.iterator
      .flatMap: e =>
        if e.from == e.to then Iterator(e) else Iterator(e, e.reversed)
      .toVector
    Undirected(
      AdjList.from(if distinct then bothWays.distinct else bothWays, vertices)
    )

  def directedMatrix[W](n: Int)(
    edge: (Int, Int) => Option[W]
  ): Directed[Int, W] =
    Directed(AdjMatrix.tabulate(n)(edge))

  def directedMatrix(
    cells: IndexedSeq[IndexedSeq[Boolean]]
  ): Directed[Int, Unit] =
    val at = AdjMatrix.square(cells)
    directedMatrix(cells.size)((i, j) => Option.when(at(i, j))(()))

  def undirectedMatrix[W](n: Int)(
    edge: (Int, Int) => Option[W]
  ): Undirected[Int, W] =
    Undirected(
      AdjMatrix.tabulate(n)((i, j) => if i <= j then edge(i, j) else edge(j, i))
    )

  def undirectedMatrix(
    cells: IndexedSeq[IndexedSeq[Boolean]]
  ): Undirected[Int, Unit] =
    val at = AdjMatrix.square(cells)
    undirectedMatrix(cells.size)((i, j) => Option.when(at(i, j))(()))

  /** Stores every vertex and edge reachable from `start`; `neighbours` is
    * called once per reachable vertex. Does not terminate on infinite graphs.
    */
  def explore[V, W](start: V)(
    neighbours: V => IterableOnce[Neighbour[V, W]]
  ): Directed[V, W] =
    exploreFrom(Iterable.single(start))(neighbours)

  def exploreFrom[V, W](starts: IterableOnce[V])(
    neighbours: V => IterableOnce[Neighbour[V, W]]
  ): Directed[V, W] =
    val adj = mutable.HashMap.empty[V, Vector[Neighbour[V, W]]]
    val queue = mutable.Queue.from(starts)
    while queue.nonEmpty do
      val v = queue.dequeue()
      if !adj.contains(v) then
        val ns = Vector.from(neighbours(v))
        adj(v) = ns
        ns.foreach(n => if !adj.contains(n.vertex) then queue.enqueue(n.vertex))
    Directed(AdjList(adj.toMap))

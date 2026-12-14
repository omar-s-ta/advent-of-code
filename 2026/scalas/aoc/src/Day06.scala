import scala.collection.mutable

object Day06 extends Day:
  type OutputOne = Int
  type OutputTwo = Seq[Position]

  extension (input: Input)
    def buildGraph: Graph.Undirected[Int, Unit] =
      val edges = input.nonEmptyLines.flatMap: str =>
        val dash = str.indexOf('-')
        val from = str.substring(0, dash).toInt
        str.substring(dash + 1).split(',').map(to => Edge(from, to.toInt))
      Graph.undirected(edges, distinct = true)

  def solveOne(input: Input): OutputOne =
    Iterator
      .unfold(Option(input.buildGraph)): graph =>
        graph.map(g => g -> g.withoutCorners)
      .find(_.vertices.size == 1)
      .map(_.vertices.head)
      .get

  def solveTwo(input: Input): OutputTwo =
    val defaults = input.pick(Defaults.sample, Defaults.real)
    val graph = input.buildGraph
    val a = graph.bfs(1)(defaults.target)
    val b = graph.bfs(2)(defaults.target)
    val c = graph.bfs(3)(defaults.target)
    points(a, b, c, defaults)

  private def points(
    a: Int,
    b: Int,
    c: Int,
    defaults: Defaults
  ): Seq[Position] =
    (defaults.a.x - a)
      .to(defaults.a.x + a)
      .flatMap: x =>
        val rest = a - (x - defaults.a.x).abs
        Seq(Position(x, defaults.a.y - rest), Position(x, defaults.a.y + rest))
      .filter: postition =>
        val eB =
          (defaults.b.x - postition.x).abs + (defaults.b.y - postition.y).abs == b
        val eC =
          (defaults.c.x - postition.x).abs + (defaults.c.y - postition.y).abs == c
        eB && eC

  extension (graph: Graph.Undirected[Int, Unit])
    def withoutCorners: Option[Graph.Undirected[Int, Unit]] =
      graph.vertices
        .find(graph.isCorner)
        .map: corner =>
          val notCentered = graph.dfs(corner, e => !graph.isCenter(e.to)).toSet
          graph.filterVertices(v => !notCentered(v))

    private def isCorner(v: Int): Boolean = graph.outDegree(v) == 2
    private def isCenter(v: Int): Boolean = graph.outDegree(v) == 4

  private final case class Defaults(
    a: Position,
    b: Position,
    c: Position,
    target: Int
  )

  private object Defaults:
    def sample: Defaults =
      Defaults(Position(11, 20), Position(10, 22), Position(12, 20), 7)
    def real: Defaults =
      Defaults(Position(47, 30), Position(29, 59), Position(56, 35), 2026)

  @main def runDay06: Unit = run("day06.txt")

import scala.collection.mutable

object Day06 extends Day:
  type OutputOne = Int
  type OutputTwo = Point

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
    val vertexPoint = input.buildGraph.points
    val points = (1 to 3).zip(defaults.points)
    Point.orientations
      .map(turn => turn -> (defaults.points(0) - turn(vertexPoint(1))))
      .collectFirst:
        case (turn, shift)
            if points.forall((v, p) => shift + turn(vertexPoint(v)) == p) =>
          shift + turn(vertexPoint(defaults.target))
      .get

  extension (graph: Graph.Undirected[Int, Unit])
    def withoutCorners: Option[Graph.Undirected[Int, Unit]] =
      graph.vertices
        .find(graph.isCorner)
        .map: corner =>
          val notCentered = graph.dfs(corner, e => !graph.isCenter(e.to)).toSet
          graph.filterVertices(v => !notCentered(v))

    def points: Int => Point =
      val corners = graph.vertices.filter(isCorner)
      val fromA = graph.bfs(corners.head)
      val length = corners.map(fromA).filter(_ > 0).min
      val fromB = graph.bfs(corners.find(fromA(_) == length).get)
      vertex =>
        val x = (fromA(vertex) - fromB(vertex) + length) / 2
        val y = (fromA(vertex) + fromB(vertex) - length) / 2
        Point(x, y)

    private def isCorner(v: Int): Boolean = graph.outDegree(v) == 2
    private def isCenter(v: Int): Boolean = graph.outDegree(v) == 4

  private final case class Defaults(points: Seq[Point], target: Int)

  private object Defaults:
    def sample: Defaults =
      Defaults(Seq(Point(11, 20), Point(10, 22), Point(12, 20)), 7)
    def real: Defaults =
      Defaults(Seq(Point(47, 30), Point(29, 59), Point(56, 35)), 2026)

  @main def runDay06: Unit = run("day06.txt")

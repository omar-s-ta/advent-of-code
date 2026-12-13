import scala.collection.mutable

object Day06 extends Day:
  type Output = Int

  def solveOne(input: Input): Output =
    Iterator
      .unfold(Option(input.buildGraph)): graph =>
        graph.map(g => g -> g.withoutCorners)
      .find(_.vertices.size == 1)
      .map(_.vertices.head)
      .get

  def solveTwo(input: Input): Output =
    0

  extension (input: Input)
    def buildGraph: Graph.Undirected[Int, Unit] =
      val edges = input.nonEmptyLines.flatMap: str =>
        val dash = str.indexOf('-')
        val from = str.substring(0, dash).toInt
        str.substring(dash + 1).split(',').map(to => Edge(from, to.toInt))
      Graph.undirected(edges, distinct = true)

  extension (graph: Graph.Undirected[Int, Unit])
    def isCorner(v: Int): Boolean = graph.outDegree(v) == 2
    def isCenter(v: Int): Boolean = graph.outDegree(v) == 4

    def withoutCorners: Option[Graph.Undirected[Int, Unit]] =
      graph.vertices
        .find(graph.isCorner)
        .map: corner =>
          val notCentered = graph.dfs(corner, e => !graph.isCenter(e.to)).toSet
          graph.filterVertices(v => !notCentered(v))

  @main def runDay06: Unit = run("day06.txt")

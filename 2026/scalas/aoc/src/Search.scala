import scala.collection.mutable

object Search:
  def bfs[S](start: S, maxDepthOpt: Option[Int] = None)(
    neighbours: (S => IterableOnce[S])
  ): Map[S, Int] =
    bfsFrom(Iterable(start), maxDepthOpt)(neighbours)

  def bfsFrom[S](starts: IterableOnce[S], maxDepthOpt: Option[Int] = None)(
    neighbours: (S => IterableOnce[S])
  ): Map[S, Int] =
    val maxDepth = maxDepthOpt.getOrElse(Int.MaxValue)
    require(maxDepth >= 0)
    val distances = mutable.HashMap.empty[S, Int]
    val queue = mutable.Queue.empty[(S, Int)]

    def visit(depth: Int)(state: S): Unit =
      if !distances.contains(state) then
        distances(state) = depth
        if depth < maxDepth then queue.enqueue(state -> depth)

    starts.iterator.foreach(visit(depth = 0))
    while queue.nonEmpty do
      val (state, depth) = queue.dequeue()
      neighbours(state).iterator.foreach(visit(depth + 1))

    distances.toMap

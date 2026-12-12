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

  def dijkstra[S, W: Numeric](start: S)(
    neighbours: (S => IterableOnce[Neighbour[S, NonNegative[W]]])
  ): Map[S, NonNegative[W]] =
    dijkstraFrom(Iterable(start))(neighbours)

  def dijkstraFrom[S, W: Numeric](starts: IterableOnce[S])(
    neighbours: (S => IterableOnce[Neighbour[S, NonNegative[W]]])
  ): Map[S, NonNegative[W]] =
    final case class Entry(distance: NonNegative[W], state: S)

    val distances = mutable.HashMap.empty[S, NonNegative[W]]
    val queue = mutable.PriorityQueue.empty[Entry](using
      Ordering[NonNegative[W]].reverse.on[Entry](_.distance)
    )

    starts.iterator.foreach: state =>
      distances(state) = NonNegative.zero
      queue.enqueue(Entry(NonNegative.zero, state))

    while queue.nonEmpty do
      val Entry(distance, state) = queue.dequeue()
      if distance <= distances(state) then // skip stale entries
        neighbours(state).iterator.foreach: neighbour =>
          val nextDistance = distance + neighbour.weight
          if distances.get(neighbour.vertex).forall(nextDistance < _) then
            distances(neighbour.vertex) = nextDistance
            queue.enqueue(Entry(nextDistance, neighbour.vertex))

    distances.toMap

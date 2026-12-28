import scala.collection.mutable

object Search:
  def bfs[S](start: S, maxDepthOpt: Option[Int] = None)(
    neighbours: S => IterableOnce[S]
  ): Map[S, Int] =
    bfsFrom(Iterable.single(start), maxDepthOpt)(neighbours)

  def bfsFrom[S](starts: IterableOnce[S], maxDepthOpt: Option[Int] = None)(
    neighbours: S => IterableOnce[S]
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

  /** Every state reachable from `start`, including `start`. Order-free: use
    * `dfs` for visit order, `bfs` for distances. Breadth-first, so memory
    * stays near the frontier size, not the graph size.
    */
  def reachable[S](start: S)(neighbours: S => IterableOnce[S]): Set[S] =
    reachableFrom(Iterable.single(start))(neighbours)

  /** `reachable` from several starts at once; `starts` is read once. */
  def reachableFrom[S](starts: IterableOnce[S])(
    neighbours: S => IterableOnce[S]
  ): Set[S] =
    val seen = mutable.HashSet.from(starts)
    val queue = mutable.Queue.from(seen)
    while queue.nonEmpty do
      neighbours(queue.dequeue()).iterator.foreach: neighbour =>
        if seen.add(neighbour) then queue.enqueue(neighbour)
    seen.toSet

  /** Splits `starts` into groups that reach each other, ordered by each
    * group's first start: `reachable` from every start not yet grouped.
    * `neighbours` must be symmetric (b in n(a) iff a in n(b)), otherwise
    * groups can overlap. Groups also include states outside `starts` that
    * `neighbours` leads to.
    * {{{
    * val in = (1 to 6).toSet
    * Search.components(1 to 6)(n => Seq(n - 2, n + 2).filter(in))
    * // Seq(Set(1, 3, 5), Set(2, 4, 6))
    * }}}
    */
  def components[S](starts: IterableOnce[S])(
    neighbours: S => IterableOnce[S]
  ): Seq[Set[S]] =
    val seen = mutable.HashSet.empty[S]
    val out = Seq.newBuilder[Set[S]]
    starts.iterator.foreach: state =>
      if !seen(state) then
        val group = reachable(state)(neighbours)
        seen ++= group
        out += group
    out.result()

  def dfs[S](start: S)(neighbours: S => IterableOnce[S]): Vector[S] =
    dfsFrom(Iterable.single(start))(neighbours)

  def dfsFrom[S](starts: IterableOnce[S])(
    neighbours: S => IterableOnce[S]
  ): Vector[S] =
    val seen = mutable.HashSet.empty[S]
    val order = Vector.newBuilder[S]
    val stack = mutable.Stack.empty[S]
    starts.iterator.foreach: start =>
      stack.push(start)
      while stack.nonEmpty do
        val state = stack.pop()
        if seen.add(state) then
          order += state
          stack.pushAll(neighbours(state).iterator.toSeq.reverse)
    order.result()

  def dijkstra[S, W: Numeric](start: S)(
    neighbours: (S => IterableOnce[Neighbour[S, NonNegative[W]]])
  ): Map[S, NonNegative[W]] =
    dijkstraFrom(Iterable.single(start))(neighbours)

  def dijkstraFrom[S, W: Numeric](starts: IterableOnce[S])(
    neighbours: S => IterableOnce[Neighbour[S, NonNegative[W]]]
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

  def aStar[S, W: Numeric](
    start: S
  )(isGoal: S => Boolean, heuristic: S => NonNegative[W])(
    neighbours: S => IterableOnce[Neighbour[S, NonNegative[W]]]
  ): Option[NonNegative[W]] =
    aStarFrom(Iterable.single(start))(isGoal, heuristic)(neighbours)

  def aStarFrom[S, W: Numeric](
    starts: IterableOnce[S]
  )(isGoal: S => Boolean, heuristic: S => NonNegative[W])(
    neighbours: S => IterableOnce[Neighbour[S, NonNegative[W]]]
  ): Option[NonNegative[W]] =
    // priority = distance so far + estimated distance left
    final case class Entry(
      priority: NonNegative[W],
      distance: NonNegative[W],
      state: S
    )

    val distances = mutable.HashMap.empty[S, NonNegative[W]]
    val queue = mutable.PriorityQueue.empty[Entry](using
      Ordering[NonNegative[W]].reverse
        .on[Entry](_.priority)
        .orElseBy(_.distance)
    )

    def push(distance: NonNegative[W])(state: S): Unit =
      distances(state) = distance
      queue.enqueue(Entry(distance + heuristic(state), distance, state))

    starts.iterator.foreach(push(NonNegative.zero))

    var found = Option.empty[NonNegative[W]]
    while found.isEmpty && queue.nonEmpty do
      val Entry(_, distance, state) = queue.dequeue()
      if distance <= distances(state) then // skip stale entries
        if isGoal(state) then found = Some(distance)
        else
          neighbours(state).iterator.foreach: neighbour =>
            val nextDistance = distance + neighbour.weight
            if distances.get(neighbour.vertex).forall(nextDistance < _) then
              push(nextDistance)(neighbour.vertex)
    found

import scala.collection.{IndexedSeqView, mutable}

/** Union-find (disjoint-set) structures: partitions of elements into non-empty,
  * non-overlapping sets that only ever merge.
  *
  *   - `DisjointSet.Ints`: dense ids `0 until size`, no hashing or boxing. The
  *     fastest; pair it with `Grid.idOf` for grid cells.
  *   - `DisjointSet.Mutable[T]`: any element type, grows as elements are added.
  *
  * Both are mutable and not thread-safe; even reads shorten paths internally
  * (path halving). Groups never split: take a `copy()` to keep a snapshot.
  * `union` returns `false` when both were already in the same set, i.e. when
  * adding that edge to a graph would close a cycle.
  */
object DisjointSet:

  /** Union-find over dense ids `0 until size`: amortised O(α(n)) `find`,
    * `union`, `connected` and `setSize`; `setOf` in O(|set|).
    *
    * An id outside `0 until size` is a bug, so it throws
    * `IndexOutOfBoundsException`; check with `contains` for external input.
    * {{{
    * val paths = DisjointSet.Ints(g.size)
    * paths.union(g.idOf(p), g.idOf(q))   // false: already connected, a cycle
    * paths.setSize(g.idOf(p))
    * }}}
    */
  final class Ints private (
    private var parent: Array[Int],
    private var sizes: Array[Int],
    private var next: Array[Int], // circular list per set, for setOf
    private var n: Int,
    private var sets: Int
  ):
    /** Number of elements. */
    def size: Int = n

    /** Number of sets; drops by one per successful `union`. */
    def setCount: Int = sets

    def isEmpty: Boolean = n == 0
    def nonEmpty: Boolean = !isEmpty

    /** `x` is a valid id (`0 until size`); never throws. */
    def contains(x: Int): Boolean = x >= 0 && x < n

    /** Adds a singleton set and returns its id, which is the previous `size`.
      */
    def add(): Int =
      if n == parent.length then grow()
      val id = n
      parent(id) = id
      sizes(id) = 1
      next(id) = id
      n += 1
      sets += 1
      id

    /** The root of `x`'s set; stable only until the next `union`. */
    def find(x: Int): Int = root(check(x))

    /** Merges the sets of `a` and `b`; `false` if already connected. */
    def union(a: Int, b: Int): Boolean = link(check(a), check(b))

    def connected(a: Int, b: Int): Boolean = find(a) == find(b)

    /** Size of `x`'s set, `x` included. */
    def setSize(x: Int): Int = sizes(find(x))

    /** All members of `x`'s set in O(|set|). */
    def setOf(x: Int): Set[Int] =
      val start = check(x)
      val b = Set.newBuilder[Int]
      var cur = start
      while
        b += cur
        cur = next(cur)
        cur != start
      do ()
      b.result()

    /** Every set, ordered by its smallest id. O(size): scanning ids in order
      * meets each set's smallest id first.
      */
    def components: Seq[Set[Int]] =
      val seenRoots = mutable.BitSet()
      val out = Seq.newBuilder[Set[Int]]
      for i <- 0 until n do if seenRoots.add(root(i)) then out += setOf(i)
      out.result()

    /** Independent copy: later changes to either don't affect the other. */
    def copy(): Ints =
      new Ints(
        java.util.Arrays.copyOf(parent, n),
        java.util.Arrays.copyOf(sizes, n),
        java.util.Arrays.copyOf(next, n),
        n,
        sets
      )

    /** Sets in `components` order, members in id order: stable across runs. */
    override def toString: String =
      show(identity, "DisjointSet.Ints")

    private[DisjointSet] def show[T](label: Int => T, name: String): String =
      components
        .map(_.toSeq.sorted.map(label).mkString("{", ", ", "}"))
        .mkString(s"$name(", ", ", ")")

    // unchecked internals, shared with Mutable

    private[DisjointSet] def root(id: Int): Int =
      var i = id
      while parent(i) != i do
        parent(i) = parent(parent(i)) // path halving: no recursion
        i = parent(i)
      i

    private[DisjointSet] def link(a: Int, b: Int): Boolean =
      val (ra, rb) = (root(a), root(b))
      if ra == rb then false
      else
        val (big, small) = if sizes(ra) >= sizes(rb) then (ra, rb) else (rb, ra)
        parent(small) = big
        sizes(big) += sizes(small)
        val tmp = next(big) // splice the two circular lists into one
        next(big) = next(small)
        next(small) = tmp
        sets -= 1
        true

    private[DisjointSet] def sizeAt(root: Int): Int = sizes(root)
    private[DisjointSet] def nextAt(i: Int): Int = next(i)

    private def check(x: Int): Int =
      if !contains(x) then
        throw IndexOutOfBoundsException(s"$x is not in 0 until $n")
      x

    private def grow(): Unit =
      val cap = math.max(8, parent.length * 2)
      parent = java.util.Arrays.copyOf(parent, cap)
      sizes = java.util.Arrays.copyOf(sizes, cap)
      next = java.util.Arrays.copyOf(next, cap)

  end Ints

  object Ints:
    /** `size` singleton sets: `{0} {1} … {size - 1}`. */
    def apply(size: Int): Ints =
      require(size >= 0, s"size must be non-negative, got $size")
      val ds = withCapacity(size)
      for _ <- 0 until size do ds.add()
      ds

    private[DisjointSet] def withCapacity(cap: Int): Ints =
      new Ints(new Array(cap), new Array(cap), new Array(cap), 0, 0)

  end Ints

  /** Union-find over elements of any type, growing as elements are added:
    * amortised O(α(n)) `union`, `connected`, `representative`, `setSize`;
    * `setOf` in O(|set|). Each call hashes its keys; when elements already are
    * `0 until n`, `DisjointSet.Ints` is several times faster.
    *
    * `union` adds missing elements. Queries on absent elements never throw:
    * `connected` is `false`, `representative` is `None`, `setSize` is `0`,
    * `setOf` is `Set.empty`.
    * {{{
    * val ds = DisjointSet.Mutable("a", "b", "c")
    * ds.union("a", "b")        // true
    * ds.union("b", "a")        // false: already connected
    * ds.components             // Seq(Set(a, b), Set(c))
    * }}}
    */
  final class Mutable[T] private[DisjointSet] (
    ids: mutable.HashMap[T, Int],
    elems: mutable.ArrayBuffer[T],
    core: Ints
  ):
    /** Number of elements. */
    def size: Int = elems.size

    /** Number of sets; `0` when empty. */
    def setCount: Int = core.setCount

    def isEmpty: Boolean = size == 0
    def nonEmpty: Boolean = !isEmpty

    def contains(x: T): Boolean = ids.contains(x)

    /** Every element in insertion order. A live view: reflects later
      * `add`/`union` calls.
      */
    def elements: IndexedSeqView[T] = elems.view

    /** Adds `x` as a singleton set if absent; `true` if it was added. */
    def add(x: T): Boolean =
      val before = size
      idOrAdd(x)
      size > before

    /** Merges the sets of `a` and `b`, adding either if missing. `true` iff two
      * different sets were merged; `false` means they were already connected,
      * so an edge a-b would close a cycle. Kruskal's MST in one line:
      * `edges.sortBy(_.weight).filter(e => ds.union(e.from, e.to))`.
      */
    def union(a: T, b: T): Boolean =
      val ia = idOrAdd(a)
      core.link(ia, idOrAdd(b))

    /** Both present and in the same set; `false` if either is absent, even when
      * `a == b`.
      */
    def connected(a: T, b: T): Boolean =
      (ids.get(a), ids.get(b)) match
        case (Some(ia), Some(ib)) => core.root(ia) == core.root(ib)
        case _                    => false

    /** A canonical member of `x`'s set (`representative(a) ==
      * representative(b)` iff `connected(a, b)`), or `None` if absent. Which
      * member is chosen can change when sets merge.
      */
    def representative(x: T): Option[T] =
      ids.get(x).map(i => elems(core.root(i)))

    /** Size of `x`'s set, or `0` if absent. */
    def setSize(x: T): Int =
      ids.get(x).fold(0)(i => core.sizeAt(core.root(i)))

    /** All members of `x`'s set in O(|set|), or `Set.empty` if absent. */
    def setOf(x: T): Set[T] =
      ids.get(x).fold(Set.empty[T])(i => core.setOf(i).map(elems))

    /** Every set, ordered by each set's first inserted element (like
      * `Search.components`). O(size).
      */
    def components: Seq[Set[T]] = core.components.map(_.map(elems))

    /** Independent copy: later changes to either don't affect the other. */
    def copy(): Mutable[T] =
      new Mutable(ids.clone(), elems.clone(), core.copy())

    /** Sets in `components` order, members in insertion order. */
    override def toString: String = core.show(elems, "DisjointSet.Mutable")

    private def idOrAdd(x: T): Int =
      ids.getOrElseUpdate(x, { elems += x; core.add() })

  end Mutable

  object Mutable:
    def empty[T]: Mutable[T] = withCapacity(0)

    /** Each element in its own singleton set. */
    def apply[T](elements: T*): Mutable[T] = from(elements)

    def from[T](elements: IterableOnce[T]): Mutable[T] =
      val m = withCapacity[T](elements.knownSize)
      elements.iterator.foreach(m.add)
      m

    /** Unions every `(a, b)` pair, plus any isolated `elements` that appear in
      * no pair (like `Graph.undirected(edges, vertices)`).
      */
    def fromPairs[T](
      pairs: IterableOnce[(T, T)],
      elements: IterableOnce[T] = Nil
    ): Mutable[T] =
      val m = from(elements)
      pairs.iterator.foreach((a, b) => m.union(a, b))
      m

    private def withCapacity[T](hint: Int): Mutable[T] =
      val cap = math.max(0, hint)
      val ids = mutable.HashMap.empty[T, Int]
      val elems = mutable.ArrayBuffer.empty[T]
      if cap > 0 then
        ids.sizeHint(cap)
        elems.sizeHint(cap)
      new Mutable(ids, elems, Ints.withCapacity(cap))

  end Mutable

end DisjointSet

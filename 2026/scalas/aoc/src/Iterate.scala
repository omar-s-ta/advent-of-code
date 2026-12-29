import scala.annotation.tailrec

/** Repeated application of a step function: a fixed count (`times`), until the
  * value stops changing (`fixedPoint`), or until no step applies (`terminal`).
  *
  * Every method is `@tailrec` and runs in O(1) stack and heap overhead beyond
  * the states themselves.
  */
object Iterate:

  /** Applies `f` `n` times (`f(...f(start))`), in O(n) time and O(1) space.
    * `n = 0` returns `start` without calling `f`; negative `n` throws
    * `IllegalArgumentException`.
    * {{{
    * Iterate.times(Direction.Up, 3)(_.turnRight) // Direction.Left
    * }}}
    */
  def times[A](start: A, n: Int)(f: A => A): A =
    require(n >= 0, s"n must be non-negative, got $n")
    @tailrec
    def loop(cur: A, rem: Int): A =
      if rem == 0 then cur else loop(f(cur), rem - 1)
    loop(start, n)

  /** Steps `start` until `f(x) == x` and returns `x`.
    *
    * Compares consecutive states with `==`, so `A` needs value equality
    * (`Grid`, `Set`, `Vector`, case classes — not `Array`, `Grid.Mutable`, or
    * `Double` subject to rounding), and `f` must eventually settle rather than
    * cycle. When `f` already knows whether anything changed, prefer `terminal`
    * to skip comparing whole states.
    * {{{
    * Iterate.fixedPoint(g)(stepAutomaton)
    * }}}
    */
  @tailrec
  def fixedPoint[A](start: A)(f: A => A): A =
    val next = f(start)
    if next == start then start else fixedPoint(next)(f)

  /** Steps `start` while `f` returns `Some`, returning the last state before
    * `None`. When `f(start)` is `None`, returns `start`.
    * {{{
    * Iterate.terminal(graph)(_.withoutCorners)
    * }}}
    */
  @tailrec
  def terminal[A](start: A)(f: A => Option[A]): A =
    f(start) match
      case Some(next) => terminal(next)(f)
      case None       => start

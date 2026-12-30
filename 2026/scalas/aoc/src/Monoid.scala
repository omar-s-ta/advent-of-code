/** An associative binary operation `combine` (`|+|`):
  * `combine(combine(x, y), z) == combine(x, combine(y, z))`.
  *
  * Covers operations like `min`, `max` (on unbounded types like `BigInt`),
  * `first`, and `last`.
  */
trait Semigroup[A]:
  def combine(a: A, b: A): A

object Semigroup:
  def apply[A](using s: Semigroup[A]): Semigroup[A] = s

  def instance[A](f: (A, A) => A): Semigroup[A] = new Semigroup[A]:
    def combine(a: A, b: A): A = f(a, b)

  /** Semigroups with no general identity (e.g. `BigInt` has no `MinValue`). */
  def min[A](using ord: Ordering[A]): Semigroup[A] = instance(ord.min)
  def max[A](using ord: Ordering[A]): Semigroup[A] = instance(ord.max)
  def first[A]: Semigroup[A] = instance((a, _) => a)
  def last[A]: Semigroup[A] = instance((_, b) => b)

  extension [A](a: A)(using s: Semigroup[A])
    infix def |+|(b: A): A = s.combine(a, b)

  extension [A](items: IterableOnce[A])
    /** Combines all elements, or `None` when empty. */
    def combineAllOption(using s: Semigroup[A]): Option[A] =
      items.iterator.reduceOption(s.combine)

  /** Additive monoid `(0, +)` for `Int`, `Long`, `BigInt`, `Double`,
    * `Rational`.
    */
  given [N](using num: Numeric[N]): Monoid[N] =
    Monoid.instance(num.zero)(num.plus)

  given [N: Numeric]: Monoid[NonNegative[N]] =
    Monoid.instance(NonNegative.zero)(_ + _)

  given Monoid[String] = Monoid.instance("")(_ + _)

  given [A]: Monoid[Vector[A]] = Monoid.instance(Vector.empty)(_ ++ _)
  given [A]: Monoid[Set[A]] = Monoid.instance(Set.empty)(_ union _)

  /** Lifts any `Semigroup[A]` (even without `empty`) into a `Monoid[Option[A]]`
    * with `None` as `empty`.
    */
  given [A](using s: Semigroup[A]): Monoid[Option[A]] =
    Monoid.instance(None):
      case (Some(a), Some(b)) => Some(s.combine(a, b))
      case (a, None)          => a
      case (None, b)          => b

  given [A, B](using sa: Semigroup[A], sb: Semigroup[B]): Semigroup[(A, B)] =
    instance((x, y) => (sa.combine(x(0), y(0)), sb.combine(x(1), y(1))))

  given [A, B](using ma: Monoid[A], mb: Monoid[B]): Monoid[(A, B)] =
    Monoid.instance((ma.empty, mb.empty)):
      case ((a1, b1), (a2, b2)) => (ma.combine(a1, a2), mb.combine(b1, b2))

  given [A, B, C](using
    sa: Semigroup[A],
    sb: Semigroup[B],
    sc: Semigroup[C]
  ): Semigroup[(A, B, C)] =
    instance: (x, y) =>
      (sa.combine(x(0), y(0)), sb.combine(x(1), y(1)), sc.combine(x(2), y(2)))

  given [A, B, C](using
    ma: Monoid[A],
    mb: Monoid[B],
    mc: Monoid[C]
  ): Monoid[(A, B, C)] =
    Monoid.instance((ma.empty, mb.empty, mc.empty)):
      case ((a1, b1, c1), (a2, b2, c2)) =>
        (ma.combine(a1, a2), mb.combine(b1, b2), mc.combine(c1, c2))

  /** Merges colliding keys with `Semigroup[V]` in O(|small| log |big|) while
    * preserving left-to-right operand order (`a` on the left, `b` on the
    * right).
    */
  given [K, V](using sv: Semigroup[V]): Monoid[Map[K, V]] =
    Monoid.instance(Map.empty): (a, b) =>
      if a.size >= b.size then
        b.foldLeft(a):
          case (map, (k, v)) =>
            map.updatedWith(k)(prev => Some(prev.fold(v)(sv.combine(_, v))))
      else
        a.foldLeft(b):
          case (map, (k, v)) =>
            map.updatedWith(k)(next => Some(next.fold(v)(sv.combine(v, _))))

end Semigroup

/** A `Semigroup` with an identity element `empty`: `combine(empty, x) == x` and
  * `combine(x, empty) == x`.
  */
trait Monoid[A] extends Semigroup[A]:
  def empty: A

object Monoid:
  export Semigroup.{|+|, combineAllOption}

  def apply[A](using m: Monoid[A]): Monoid[A] = m

  def instance[A](emptyValue: A)(f: (A, A) => A): Monoid[A] = new Monoid[A]:
    val empty: A = emptyValue
    def combine(a: A, b: A): A = f(a, b)

  extension [A](items: IterableOnce[A])
    /** Combines all elements, or `empty` when empty. */
    def combineAll(using m: Monoid[A]): A =
      items.iterator.foldLeft(m.empty)(m.combine)

    /** Maps each element with `f` and combines the results in a single pass. */
    def foldMap[B](f: A => B)(using m: Monoid[B]): B =
      items.iterator.foldLeft(m.empty)((acc, a) => m.combine(acc, f(a)))

end Monoid

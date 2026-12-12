/* A value guaranteed to be >= 0. Literals are checked at compile time, runtime
 * values once at construction via `unsafe` or `from`.
 */
opaque type NonNegative[T] = T

object NonNegative:
  def zero[T](using num: Numeric[T]): NonNegative[T] = num.zero

  inline def apply(inline n: Int): NonNegative[Int] =
    inline if n >= 0 then n
    else
      compiletime.error(
        "must be non-negative; use NonNegative.unsafe for runtime values"
      )

  inline def apply(inline n: Long): NonNegative[Long] =
    inline if n >= 0 then n
    else
      compiletime.error(
        "must be non-negative; use NonNegative.unsafe for runtime values"
      )

  inline def apply(inline n: Double): NonNegative[Double] =
    inline if n >= 0 then n
    else
      compiletime.error(
        "must be non-negative; use NonNegative.unsafe for runtime values"
      )

  def unsafe[T](n: T)(using num: Numeric[T]): NonNegative[T] =
    require(num.gteq(n, num.zero), s"must be non-negative: $n")
    n

  def from[T](n: T)(using num: Numeric[T]): Option[NonNegative[T]] =
    Option.when(num.gteq(n, num.zero))(n)

  given [T](using num: Numeric[T]): Ordering[NonNegative[T]] = num

  extension [T](a: NonNegative[T]) def value: T = a

  extension [T](a: NonNegative[T])(using num: Numeric[T])
    def +(b: NonNegative[T]): NonNegative[T] = num.plus(a, b)
    def <(b: NonNegative[T]): Boolean = num.lt(a, b)
    def <=(b: NonNegative[T]): Boolean = num.lteq(a, b)

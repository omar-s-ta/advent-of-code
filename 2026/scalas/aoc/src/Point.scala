/** A Cartesian point: `x` grows right, `y` grows up. Moves with `Cardinal`. For
  * cells of a 2D array, use `Position`.
  */
final case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)
  def -(other: Point): Point = Point(x - other.x, y - other.y)

  def *(factor: Int): Point = Point(x * factor, y * factor)

  def +(cardinal: Cardinal): Point = Point(x + cardinal.dx, y + cardinal.dy)

  def -(cardinal: Cardinal): Point = Point(x - cardinal.dx, y - cardinal.dy)

  def manhattan(other: Point): Int =
    (x - other.x).abs + (y - other.y).abs

  def hypoth(other: Point): Double =
    math.hypot(x - other.x, y - other.y)

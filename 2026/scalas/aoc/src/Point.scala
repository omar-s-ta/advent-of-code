/** A Cartesian point: `x` grows right, `y` grows up. Moves with `Cardinal`. For
  * cells of a 2D array, use `Position`.
  */
final case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)
  def -(other: Point): Point = Point(x - other.x, y - other.y)

  def *(factor: Int): Point = Point(x * factor, y * factor)

  def +(cardinal: Cardinal): Point = Point(x + cardinal.dx, y + cardinal.dy)

  def -(cardinal: Cardinal): Point = Point(x - cardinal.dx, y - cardinal.dy)

  def +(compass: Compass): Point = Point(x + compass.dx, y + compass.dy)

  def -(compass: Compass): Point = Point(x - compass.dx, y - compass.dy)

  def manhattan(other: Point): Int =
    (x - other.x).abs + (y - other.y).abs

  def hypoth(other: Point): Double =
    math.hypot(x - other.x, y - other.y)

  /** 90° counter-clockwise around (0, 0): right becomes up. */
  def turnLeft: Point = Point(-y, x)

  /** 90° clockwise around (0, 0): up becomes right. */
  def turnRight: Point = Point(y, -x)

  /** Mirror left ↔ right: negates `x`. */
  def flipX: Point = Point(-x, y)

  /** Mirror top ↔ bottom: negates `y`. */
  def flipY: Point = Point(x, -y)

object Point:
  val orientations: Seq[Point => Point] =
    for
      flipped <- Seq(false, true)
      turns <- 0 until 4
    yield point =>
      Iterator
        .iterate(if flipped then point.flipX else point)(_.turnRight)
        .drop(turns)
        .next()

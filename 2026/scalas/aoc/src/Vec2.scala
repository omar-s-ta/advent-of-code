/** A Cartesian point with decimal coordinates: `x` grows right, `y` grows up.
  * For integer grids, use `Point`.
  */
final case class Vec2(x: Double, y: Double):
  def +(other: Vec2): Vec2 = Vec2(x + other.x, y + other.y)
  def -(other: Vec2): Vec2 = Vec2(x - other.x, y - other.y)

  def *(factor: Double): Vec2 = Vec2(x * factor, y * factor)
  def /(divisor: Double): Vec2 = Vec2(x / divisor, y / divisor)

  def +(cardinal: Cardinal): Vec2 = Vec2(x + cardinal.dx, y + cardinal.dy)
  def -(cardinal: Cardinal): Vec2 = Vec2(x - cardinal.dx, y - cardinal.dy)

  def +(compass: Compass): Vec2 = Vec2(x + compass.dx, y + compass.dy)
  def -(compass: Compass): Vec2 = Vec2(x - compass.dx, y - compass.dy)

  def manhattan(other: Vec2): Double =
    (x - other.x).abs + (y - other.y).abs

  def hypoth(other: Vec2): Double =
    math.hypot(x - other.x, y - other.y)

  /** 90° counter-clockwise around (0, 0): right becomes up. */
  def turnLeft: Vec2 = Vec2(-y, x)

  /** 90° clockwise around (0, 0): up becomes right. */
  def turnRight: Vec2 = Vec2(y, -x)

  /** Counter-clockwise rotation around (0, 0) by `radians`. Use
    * `math.toRadians(degrees)` to convert.
    */
  def rotate(radians: Double): Vec2 =
    val (s, c) = (math.sin(radians), math.cos(radians))
    Vec2(x * c - y * s, x * s + y * c)

  /** Mirror left ↔ right: negates `x`. */
  def flipX: Vec2 = Vec2(-x, y)

  /** Mirror top ↔ bottom: negates `y`. */
  def flipY: Vec2 = Vec2(x, -y)

  /** Equality with tolerance. Plain `==` on doubles fails after arithmetic. */
  def ~=(other: Vec2, eps: Double = 1e-9): Boolean =
    (x - other.x).abs < eps && (y - other.y).abs < eps

  /** Rounds to the nearest integer grid point. */
  def round: Point = Point(math.round(x).toInt, math.round(y).toInt)

object Vec2:
  val origin: Vec2 = Vec2(0.0, 0.0)

  def apply(x: Int, y: Int): Vec2 = Vec2(x.toDouble, y.toDouble)

  /** Longs above 2^53 lose precision as doubles. */
  def apply(x: Long, y: Long): Vec2 = Vec2(x.toDouble, y.toDouble)

  extension (p: Point) def toVec2: Vec2 = Vec2(p.x, p.y)

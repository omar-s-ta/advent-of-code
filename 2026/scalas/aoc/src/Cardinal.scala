/** A step between Cartesian points: x grows right, y grows up. For 2D arrays,
  * use `Direction`.
  */
enum Cardinal(val dx: Int, val dy: Int):
  case Up extends Cardinal(0, 1)
  case Right extends Cardinal(1, 0)
  case Down extends Cardinal(0, -1)
  case Left extends Cardinal(-1, 0)

  def turnRight: Cardinal =
    Cardinal.fromOrdinal((ordinal + 1) % Cardinal.count)

  def turnLeft: Cardinal =
    Cardinal.fromOrdinal((ordinal + 3) % Cardinal.count)

  def opposite: Cardinal =
    Cardinal.fromOrdinal((ordinal + 2) % Cardinal.count)

  def move(steps: Int): Point =
    Point(dx * steps, dy * steps)

  /** Relies on both enums listing clockwise from Up/N. */
  def toCompass: Compass = Compass.fromOrdinal(ordinal * 2)

object Cardinal:
  private val count: Int = values.length

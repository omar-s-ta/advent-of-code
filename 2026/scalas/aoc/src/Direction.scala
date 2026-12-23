/** A step between cells of a 2D array: rows grow down, columns grow right. For
  * Cartesian points, use `Cardinal`.
  */
enum Direction(val dr: Int, val dc: Int):
  case Up extends Direction(-1, 0)
  case Right extends Direction(0, 1)
  case Down extends Direction(1, 0)
  case Left extends Direction(0, -1)

  def turnRight: Direction =
    Direction.fromOrdinal((ordinal + 1) % Direction.count)

  def turnLeft: Direction =
    Direction.fromOrdinal((ordinal + 3) % Direction.count)

  def opposite: Direction =
    Direction.fromOrdinal((ordinal + 2) % Direction.count)

  def move(steps: Int): Position =
    Position(dr * steps, dc * steps)

  /** Relies on both enums listing clockwise from Up. */
  def toDirection8: Direction8 = Direction8.fromOrdinal(ordinal * 2)

object Direction:
  private val count: Int = values.length

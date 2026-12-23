/** One of 8 steps between cells of a 2D array: rows grow down, columns grow
  * right. Clockwise from Up. For the 4 orthogonal steps only, use `Direction`.
  * For Cartesian points, use `Compass`.
  */
enum Direction8(val dr: Int, val dc: Int):
  case Up extends Direction8(-1, 0)
  case UpRight extends Direction8(-1, 1)
  case Right extends Direction8(0, 1)
  case DownRight extends Direction8(1, 1)
  case Down extends Direction8(1, 0)
  case DownLeft extends Direction8(1, -1)
  case Left extends Direction8(0, -1)
  case UpLeft extends Direction8(-1, -1)

  def isDiagonal: Boolean = dr != 0 && dc != 0

  /** 45° steps. */
  def turnRight: Direction8 = rotate(1)
  def turnLeft: Direction8 = rotate(-1)

  /** 90° steps. */
  def turnRight90: Direction8 = rotate(2)
  def turnLeft90: Direction8 = rotate(-2)

  def opposite: Direction8 = rotate(4)

  /** `n` steps of 45°, clockwise for positive `n`. */
  def rotate(n: Int): Direction8 =
    Direction8.fromOrdinal(Math.floorMod(ordinal + n, Direction8.count))

  def move(steps: Int): Position = Position(dr * steps, dc * steps)

  /** `None` for diagonals. Relies on both enums listing clockwise from Up. */
  def toDirection: Option[Direction] =
    Option.when(!isDiagonal)(Direction.fromOrdinal(ordinal / 2))

object Direction8:
  private val count: Int = values.length

  val orthogonal: IndexedSeq[Direction8] =
    values.toIndexedSeq.filterNot(_.isDiagonal)

  val diagonal: IndexedSeq[Direction8] =
    values.toIndexedSeq.filter(_.isDiagonal)

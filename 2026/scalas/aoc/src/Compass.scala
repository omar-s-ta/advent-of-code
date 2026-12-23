/** One of 8 steps between Cartesian points: x grows right, y grows up.
  * Clockwise from N. For the 4 orthogonal steps only, use `Cardinal`. For 2D
  * arrays, use `Direction8`.
  */
enum Compass(val dx: Int, val dy: Int):
  case N extends Compass(0, 1)
  case NE extends Compass(1, 1)
  case E extends Compass(1, 0)
  case SE extends Compass(1, -1)
  case S extends Compass(0, -1)
  case SW extends Compass(-1, -1)
  case W extends Compass(-1, 0)
  case NW extends Compass(-1, 1)

  def isDiagonal: Boolean = dx != 0 && dy != 0

  /** 45° steps. */
  def turnRight: Compass = rotate(1)
  def turnLeft: Compass = rotate(-1)

  /** 90° steps. */
  def turnRight90: Compass = rotate(2)
  def turnLeft90: Compass = rotate(-2)

  def opposite: Compass = rotate(4)

  /** `n` steps of 45°, clockwise for positive `n`. */
  def rotate(n: Int): Compass =
    Compass.fromOrdinal(Math.floorMod(ordinal + n, Compass.count))

  def move(steps: Int): Point = Point(dx * steps, dy * steps)

  /** `None` for diagonals. Relies on both enums listing clockwise from Up/N. */
  def toCardinal: Option[Cardinal] =
    Option.when(!isDiagonal)(Cardinal.fromOrdinal(ordinal / 2))

object Compass:
  private val count: Int = values.length

  val orthogonal: IndexedSeq[Compass] =
    values.toIndexedSeq.filterNot(_.isDiagonal)

  val diagonal: IndexedSeq[Compass] =
    values.toIndexedSeq.filter(_.isDiagonal)

/** A cell of a 2D array: `row` grows down, `col` grows right. Moves with
  * `Direction`. For Cartesian points, use `Point`.
  */
final case class Position(row: Int, col: Int):
  def +(other: Position): Position = Position(row + other.row, col + other.col)
  def -(other: Position): Position = Position(row - other.row, col - other.col)

  def *(factor: Int): Position = Position(row * factor, col * factor)

  def +(direction: Direction): Position =
    Position(row + direction.dr, col + direction.dc)

  def -(direction: Direction): Position =
    Position(row - direction.dr, col - direction.dc)

  def +(direction: Direction8): Position =
    Position(row + direction.dr, col + direction.dc)

  def -(direction: Direction8): Position =
    Position(row - direction.dr, col - direction.dc)

  def manhattan(other: Position): Int =
    (row - other.row).abs + (col - other.col).abs

  def hypoth(other: Position): Double =
    math.hypot(row - other.row, col - other.col)

  def wrap(rows: Int, cols: Int): Position =
    require(rows > 0 && cols > 0, "values must be positive integers.")
    Position(row % rows, col % cols)

  /** Directions whose target position passes `allowed`, clockwise from Up.
    * {{{
    * p.directions4(g.contains)                       // stays inside grid g
    * p.directions4(q => g.getOrElse(q, '#') != '#')  // inside and not a wall
    * }}}
    * With `g.contains`, the order matches `g.neighbours4(p)`.
    */
  def directions4(pred: Position => Boolean): Seq[Direction] =
    Position.dirs4.filter(d => pred(this + d))

  /** `directions4` including diagonals, clockwise from Up. */
  def directions8(pred: Position => Boolean): Seq[Direction8] =
    Position.dirs8.filter(d => pred(this + d))

  /** The 4 orthogonal neighbours, clockwise from Up. Unbounded: may be negative
    * or past a grid's edge, so filter as needed:
    * {{{
    * p.neighbours4.filter(g.contains)                       // inside grid g
    * p.neighbours4.filter(q => g.getOrElse(q, '#') != '#')  // and not a wall
    * }}}
    * No `neighbours4(pred)` overload on purpose: `p.neighbours4(g.contains)`
    * would be ambiguous with `Seq.apply(index)`.
    */
  def neighbours4: Seq[Position] =
    Position.dirs4.map(this + _)

  /** All 8 neighbours including diagonals, clockwise from Up. Unbounded. */
  def neighbours8: Seq[Position] =
    Position.dirs8.map(this + _)

  /** The direction from here toward `other`, when they share a row or column,
    * at any distance. `None` if they are equal or not aligned.
    * {{{
    * Position(2, 2).directionTo(Position(2, 9))  // Some(Right)
    * Position(2, 2).directionTo(Position(5, 3))  // None: not aligned
    * }}}
    */
  def directionTo(other: Position): Option[Direction] =
    val (dr, dc) = ((other.row - row).sign, (other.col - col).sign)
    Position.dirs4.find(d => d.dr == dr && d.dc == dc)

  /** `directionTo` including exact diagonals (|Δrow| == |Δcol|). `None` if
    * equal or not on one of the 8 lines through here.
    */
  def direction8To(other: Position): Option[Direction8] =
    val (dr, dc) = (other.row - row, other.col - col)
    if dr != 0 && dc != 0 && dr.abs != dc.abs then None
    else Position.dirs8.find(d => d.dr == dr.sign && d.dc == dc.sign)

object Position:
  // cached: an enum's `values` clones its array on every call
  private val dirs4: Vector[Direction] = Direction.values.toVector
  private val dirs8: Vector[Direction8] = Direction8.values.toVector

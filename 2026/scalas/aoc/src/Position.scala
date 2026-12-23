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

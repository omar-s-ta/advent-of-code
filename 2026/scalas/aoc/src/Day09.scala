import scala.annotation.tailrec

object Day09 extends Day:
  type OutputOne = Long
  type OutputTwo = Long

  enum Trace(val ch: Char, val cost: Long, val directions: Set[Direction]):
    case Vertical extends Trace('|', 2, Set(Direction.Up, Direction.Down))
    case Horizontal extends Trace('-', 3, Set(Direction.Left, Direction.Right))
    case DownRight extends Trace('F', 5, Set(Direction.Down, Direction.Right))
    case DownLeft extends Trace('7', 7, Set(Direction.Down, Direction.Left))
    case UpRight extends Trace('L', 11, Set(Direction.Up, Direction.Right))
    case UpLeft extends Trace('J', 13, Set(Direction.Up, Direction.Left))

  object Trace:
    val byChar: Map[Char, Trace] = values.map(tr => tr.ch -> tr).toMap
    val byDirections: Map[Set[Direction], Trace] =
      values.map(tr => tr.directions -> tr).toMap

  def solveOne(input: Input): OutputOne =
    Grid
      .fromLines(input.nonEmptyLines)
      .adapt
      .tracesSum

  def solveTwo(input: Input): OutputTwo = 0

  extension (grid: Grid[Char])
    @tailrec
    def adapt: Grid[Char] =
      val next = withTraces
      if next == grid then grid else next.adapt

    def tracesSum: Long =
      grid.enumerateWithPosition
        .flatMap((p, c) => Trace.byChar.get(c).map(_.cost * p.factor))
        .sum

    private def withTraces: Grid[Char] =
      grid.mapWithPosition((p, c) => if c.isDamaged then solveTrace(p) else c)

    private def solveTrace(p: Position): Char =
      connections(p)
        .map(dirs => Trace.byDirections(dirs.toSet).ch)
        .getOrElse(grid(p))

    private def connections(p: Position): Option[Seq[Direction]] =
      val fromTraces = pointingTo(p)
      val directions = if fromTraces.size == 2 then fromTraces
      else fromTraces ++ damagedSides(p)
      Option.when(directions.size == 2)(directions)

    private def damagedSides(p: Position): Seq[Direction] =
      p.directions4(q => grid.contains(q) && grid(q).isDamaged)

    private def pointingTo(p: Position): Seq[Direction] =
      p.directions4(grid.contains)
        .filter: dir =>
          Trace.byChar
            .get(grid(p + dir))
            .exists(_.directions.contains(dir.opposite))

  end extension

  extension (position: Position)
    def factor: Long = 1L + position.row + 1000 * position.col

  extension (ch: Char) def isDamaged: Boolean = ch == '.'

  @main def runDay09: Unit = run("day09.txt")

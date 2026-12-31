package year2026

import elven.all.*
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

  def solveOne(input: Input): OutputOne = solve(input, avoidShortLoops = false)
  def solveTwo(input: Input): OutputTwo = solve(input, avoidShortLoops = true)

  private def solve(input: Input, avoidShortLoops: Boolean): Long =
    Board(Grid.Mutable.fromLines(input.nonEmptyLines), avoidShortLoops).repair()

  final private class Board(grid: Grid.Mutable[Char], avoidShortLoops: Boolean):
    private val totalCells = grid.count(!_.isObstacle)
    private val paths = DisjointSet.Mutable.empty[Position]

    if avoidShortLoops then
      for p <- grid.positions; d <- grid(p).directionsOut do linkIfMutual(p)(d)

    def repair(): Long =
      sweep(grid.findAll(_.isDamaged).toVector)
      grid.tracesSum

    @tailrec
    private def sweep(damaged: Vector[Position]): Unit =
      val remaining = damaged.filterNot(tryRepair)
      if remaining.size < damaged.size then sweep(remaining)

    private def tryRepair(p: Position): Boolean =
      forcedDirs(p) match
        case Some(dirs) =>
          grid(p) = Trace.byDirections(dirs.toSet).ch
          if avoidShortLoops then dirs.foreach(linkIfMutual(p))
          true
        case None => false

    private def forcedDirs(p: Position): Option[Seq[Direction]] =
      val fromTraces = incomingDirs(p)
      val dirs =
        if fromTraces.size == 2 then fromTraces
        else
          fromTraces ++ p.directions4: q =>
            isOpen(q) && !closesLoop(p, q, fromTraces)
      Option.when(dirs.size == 2)(dirs)

    private def closesLoop(
      p: Position,
      q: Position,
      fromTraces: Seq[Direction]
    ): Boolean =
      avoidShortLoops && fromTraces.exists: dp =>
        incomingDirs(q).exists: dq =>
          val (np, nq) = (p + dp, q + dq)
          paths.connected(np, nq) && paths.setSize(np) + 2 < totalCells

    private def isOpen(p: Position): Boolean =
      grid.contains(p) && grid(p).isDamaged

    private def linkIfMutual(p: Position)(d: Direction): Unit =
      if pointsAt(p)(d) then paths.union(p, p + d)

    private def incomingDirs(p: Position): Seq[Direction] =
      p.directions4(grid.contains).filter(pointsAt(p))

    private def pointsAt(p: Position)(d: Direction): Boolean =
      grid.contains(p + d) && grid(p + d).directionsOut.contains(d.opposite)

  end Board

  extension (grid: GridLike[Char])
    def tracesSum: Long =
      grid.enumerateWithPosition
        .foldMap: (p, c) =>
          Trace.byChar.get(c).fold(0L)(_.cost * p.factor)

  extension (position: Position) def factor: Long = 1L + position.row + 1000 * position.col

  extension (ch: Char)
    def isObstacle: Boolean = ch == '#'
    def isDamaged: Boolean = ch == '.'
    def directionsOut: Set[Direction] =
      Trace.byChar.get(ch).map(_.directions).getOrElse(Set.empty)
  end extension

  @main def runDay09: Unit = run("year2026/day09.txt")
end Day09

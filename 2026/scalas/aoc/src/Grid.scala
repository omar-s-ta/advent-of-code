import scala.collection.{IndexedSeqView, View}
import scala.reflect.ClassTag

/** Read-only API shared by `Grid` and `Grid.Mutable`: a `rows` × `cols` 2D
  * array stored row-major in 1D, so cell (r, c) lives at index `r * cols + c`.
  * Cells are addressed by `Position` or by `(row, col)`; rows grow down,
  * columns grow right, matching `Direction` and `Direction8`.
  *
  * Covariant: read-only helpers taking `GridLike[Tile]` accept a grid of any
  * `Tile` subtype. `Grid` and `Grid.Mutable` stay invariant so a wrong-type
  * write fails to compile.
  *
  * Laziness rule: results that grow with the grid (`positions`, `findAll`,
  * `values`) are lazy, reusable views; small fixed-size results (`row`,
  * `neighbours4`) are strict snapshots.
  *
  * Queries never write. To change the cells they return, write them yourself:
  * `g.mutate(m => for p <- ps do m(p) = v)` on `Grid`, or
  * `for p <- ps do m(p) = v` on `Grid.Mutable`.
  */
trait GridLike[+T]:
  def rows: Int
  def cols: Int

  /** Every cell in row-major order. Lazy and reusable; on `Grid.Mutable` it is
    * live, so later writes show up in it.
    */
  def values: IndexedSeqView[T]

  /** Dense id of `p` in `0 until size`, row-major (`row * cols + col`): a key
    * for arrays, bit sets or `DisjointSet` indexed by cell. Throws
    * `IndexOutOfBoundsException` outside the grid, where the bare formula would
    * silently alias another cell.
    * {{{
    * val paths = DisjointSet.Ints(g.size)
    * paths.union(g.idOf(p), g.idOf(q))
    * }}}
    */
  final def idOf(p: Position): Int = checkedIndex(p)
  final def idOf(r: Int, c: Int): Int = checkedIndex(r, c)

  /** Inverse of `idOf`. Throws `IndexOutOfBoundsException` outside
    * `0 until size`.
    */
  final def positionOf(id: Int): Position =
    if id < 0 || id >= size then
      throw IndexOutOfBoundsException(s"id $id outside 0 until $size")
    position(id)

  /** Unchecked read of the 1D storage; callers guarantee `0 <= i < size`. */
  protected def at(i: Int): T

  final def size: Int = rows * cols

  /** Unchecked: `(r, c)` outside the grid silently aliases another cell, e.g.
    * `c = cols` reads the first cell of the next row. Use `checkedIndex` for
    * caller-supplied coordinates.
    */
  protected final def index(r: Int, c: Int): Int = r * cols + c
  protected final def index(p: Position): Int = index(p.row, p.col)

  /** Inverse of `index`. */
  protected final def position(i: Int): Position = Position(i / cols, i % cols)

  /** `index`, but throws `IndexOutOfBoundsException` outside the grid. */
  protected final def checkedIndex(r: Int, c: Int): Int =
    if !contains(r, c) then
      throw IndexOutOfBoundsException(s"($r, $c) outside ${rows}x${cols}")
    index(r, c)
  protected final def checkedIndex(p: Position): Int =
    checkedIndex(p.row, p.col)

  final def containsRow(r: Int): Boolean = r >= 0 && r < rows
  final def containsCol(c: Int): Boolean = c >= 0 && c < cols
  final def contains(r: Int, c: Int): Boolean = containsRow(r) && containsCol(c)
  final def contains(p: Position): Boolean = contains(p.row, p.col)

  /** In the first or last row or column. False outside the grid. In a grid with
    * 1 row or 1 column, every cell is on the border.
    */
  final def onBorder(r: Int, c: Int): Boolean =
    contains(r, c) && (r == 0 || r == rows - 1 || c == 0 || c == cols - 1)
  final def onBorder(p: Position): Boolean = onBorder(p.row, p.col)

  /** One of the (up to) 4 corner cells. False outside the grid. A 1x1 grid's
    * only cell is a corner; a 1xN grid has 2 corners.
    */
  final def isCorner(r: Int, c: Int): Boolean =
    contains(r, c) && (r == 0 || r == rows - 1) && (c == 0 || c == cols - 1)
  final def isCorner(p: Position): Boolean = isCorner(p.row, p.col)

  /** True for any grid with 0 rows or 0 columns, e.g. 3x0. */
  def isEmpty: Boolean = size == 0
  def nonEmpty: Boolean = !isEmpty

  /** Throws `IndexOutOfBoundsException` outside the grid. For a fallback, use
    * `get` or `getOrElse`.
    */
  def apply(r: Int, c: Int): T =
    at(checkedIndex(r, c))

  def apply(p: Position): T =
    apply(p.row, p.col)

  /** `None` outside the grid. */
  def get(r: Int, c: Int): Option[T] =
    Option.when(contains(r, c))(at(index(r, c)))

  def get(p: Position): Option[T] =
    get(p.row, p.col)

  /** `default` outside the grid, e.g. treat out-of-bounds as a wall:
    * `g.getOrElse(p, '#')`.
    */
  def getOrElse[T1 >: T](r: Int, c: Int, default: => T1): T1 =
    if contains(r, c) then at(index(r, c)) else default
  def getOrElse[T1 >: T](p: Position, default: => T1): T1 =
    getOrElse(p.row, p.col, default)

  /** Every position in row-major order. Lazy and reusable, with O(1) `apply`
    * and `size`.
    */
  def positions: IndexedSeqView[Position] =
    (0 until size).view.map(position)

  /** Every `(position, cell)` pair in row-major order. Lazy and reusable. */
  def enumerateWithPosition: IndexedSeqView[(Position, T)] =
    (0 until size).view.map(i => position(i) -> at(i))

  /** Snapshot of row `r`: compares and hashes by content, so it works with `==`
    * and as a `Set`/`Map` key. Throws outside the grid.
    */
  def row(r: Int): IndexedSeq[T] =
    if !containsRow(r) then
      throw new IndexOutOfBoundsException(s"row $r outside 0 until $rows")
    IndexedSeq.tabulate(cols)(c => at(index(r, c)))

  /** Snapshot of column `c`, top to bottom. Same guarantees as `row`. */
  def col(c: Int): IndexedSeq[T] =
    if !containsCol(c) then
      throw new IndexOutOfBoundsException(s"col $c outside 0 until $cols")
    IndexedSeq.tabulate(rows)(r => at(index(r, c)))

  /** Inverse of `Grid.fromRows`: one snapshot `IndexedSeq` per row. */
  def toRows: IndexedSeq[IndexedSeq[T]] =
    (0 until rows).map(row)

  /** In-bounds orthogonal neighbours of `p`, clockwise from Up: 4 inside, 3 on
    * an edge, 2 in a corner. Strict, so safe to traverse more than once.
    */
  def neighbours4(p: Position): Seq[Position] =
    GridLike.dirs4.map(p + _).filter(contains)

  /** In-bounds neighbours of `p` including diagonals, clockwise from Up: 8
    * inside, 5 on an edge, 3 in a corner.
    */
  def neighbours8(p: Position): Seq[Position] =
    GridLike.dirs8.map(p + _).filter(contains)

  // Connectivity. Two kinds of question, each for one start or for all groups:
  //   per-cell rule (may I enter q?)     flood / floodFrom   regions, regionsBy, regionsWhere
  //   pairwise link (do p and q join?)   Search.reachable    components
  // All are read-only; see the trait doc for writing the results back.

  /** Cells reachable from `start` by stepping into cells that pass `pred`,
    * 4-way unless `diagonals`. Read-only: returns positions, changes nothing.
    * `start` is included even if `!pred(start)`; outside the grid gives
    * `Set.empty` (unlike `apply`, which throws).
    * {{{
    * g.flood(p)(g(_) != '#')                  // open area around p
    * g.flood(p)(q => g(q) == g(p))            // p's same-value region
    * g.flood(p)(q => key(q) == key(p))        // p's region by a key
    *
    * // paint it: Grid returns a new grid, Mutable writes in place
    * val painted = g.mutate(m => for q <- g.flood(p)(g(_) == '.') do m(q) = 'X')
    * for q <- m.flood(p)(m(_) == '.') do m(q) = 'X'
    * }}}
    * Safe to paint in a loop like this: the whole set is found before the first
    * write, so writes can't change what the flood reaches.
    *
    * For rules comparing the cell you leave with the one you enter, use
    * `Search.reachable`.
    */
  def flood(start: Position, diagonals: Boolean = false)(
    pred: Position => Boolean
  ): Set[Position] =
    floodFrom(Iterator.single(start), diagonals)(pred)

  /** `flood` from several starts at once; starts outside the grid are skipped,
    * the rest are always included.
    * {{{
    * val open = (p: Position) => g(p) == '.'
    * g.floodFrom(g.positions.filter(g.onBorder).filter(open))(open) // outside
    * }}}
    */
  def floodFrom(
    starts: IterableOnce[Position],
    diagonals: Boolean = false
  )(pred: Position => Boolean): Set[Position] =
    Search.reachableFrom(starts.iterator.filter(contains)): p =>
      val neighbours = if diagonals then neighbours8(p) else neighbours4(p)
      neighbours.filter(pred)

  /** Splits `starts` into groups of touching cells, joining `p` and a neighbour
    * `q` when `linked(p, q)`; ordered by each group's first start. The general
    * form behind `regions*`: use it when joining depends on both cells, not on
    * each one alone.
    *
    * `linked` must be symmetric (`linked(p, q) == linked(q, p)`), otherwise a
    * cell can land in several groups. Groups also grow through cells not in
    * `starts` if `linked` lets them; starts outside the grid are skipped.
    * {{{
    * // pipes that point at each other; a per-cell rule can't see this
    * g.components(g.findAll(isPipe)): (p, q) =>
    *   p.directionTo(q).exists(d => ends(g(p))(d) && ends(g(q))(d.opposite))
    * }}}
    */
  def components(starts: IterableOnce[Position], diagonals: Boolean = false)(
    linked: (Position, Position) => Boolean
  ): Seq[Set[Position]] =
    Search.components(starts.iterator.filter(contains)): p =>
      val neighbours = if diagonals then neighbours8(p) else neighbours4(p)
      neighbours.filter(linked(p, _))

  /** `components` over every cell, 4-way. For 8-way:
    * `g.components(diagonals = true)(linked)`; for a subset of cells, pass the
    * starts: `g.components(cells)(linked)`.
    * {{{
    * g.components((p, q) => linkedPipes(p, q))
    * }}}
    */
  def components(linked: (Position, Position) => Boolean): Seq[Set[Position]] =
    components(diagonals = false)(linked)

  /** `components` over every cell, 8-way if `diagonals`. */
  def components(diagonals: Boolean)(
    linked: (Position, Position) => Boolean
  ): Seq[Set[Position]] =
    components(positions, diagonals)(linked)

  /** Every same-value 4-way region; each cell in exactly one, ordered by first
    * cell (row-major). For one cell's region: `g.flood(p)(q => g(q) == g(p))`.
    */
  def regions: Seq[Set[Position]] = regions(diagonals = false)

  /** `regions`, 8-way if `diagonals`. */
  def regions(diagonals: Boolean): Seq[Set[Position]] =
    regionsBy(apply(_), diagonals)

  /** Every region of touching cells with equal `key`; each cell in exactly one,
    * ordered by first cell (row-major). The key sees the position, so it can
    * use the value (`p => isWall(g(p))`) or the place (`_.row < 5`). Different
    * values with the same key join.
    */
  def regionsBy[K](
    key: Position => K,
    diagonals: Boolean = false
  ): Seq[Set[Position]] =
    components(positions, diagonals)((p, q) => key(p) == key(q))

  /** Groups of touching cells that pass `pred`; cells failing it belong to no
    * group and separate the others. Ordered by first cell (row-major).
    * {{{
    * g.regionsWhere(g(_) != '.')          // islands of non-empty cells
    * g.regionsWhere(g(_) == '#', true)    // 8-way blobs of '#'
    * }}}
    * `pred` sees one cell at a time: touching cells join even if they don't
    * "connect" in your puzzle's sense. For that, use `components`.
    */
  def regionsWhere(
    pred: Position => Boolean,
    diagonals: Boolean = false
  ): Seq[Set[Position]] =
    components(positions.filter(pred), diagonals)((_, q) => pred(q))

  /** First matching position in row-major order; stops at the first match. */
  def find(pred: T => Boolean): Option[Position] =
    (0 until size).find(i => pred(at(i))).map(position)

  /** Every matching position in row-major order. Lazy and reusable, but each
    * traversal rescans the grid: call `.toVector` once if you reuse it.
    */
  def findAll(pred: T => Boolean): View[Position] =
    (0 until size).view.filter(i => pred(at(i))).map(position)

  def count(pred: T => Boolean): Int =
    (0 until size).count(i => pred(at(i)))

  /** Rows joined by `\n`, no trailing newline. For non-empty `Char` grids
    * (without `\r`/`\n` cells) this round-trips:
    * `Grid.parse(g.mkString()) == g`.
    */
  def mkString(show: T => String = _.toString): String =
    (0 until rows).map(r => row(r).map(show).mkString).mkString("\n")

  /** `Grid(RxC)` header, then the cells on the following lines. */
  override def toString(): String =
    if isEmpty then s"Grid(${rows}x${cols})"
    else s"Grid(${rows}x${cols})\n${this.mkString()}"

end GridLike

object GridLike:
  private val dirs4: Vector[Direction] = Direction.values.toVector
  private val dirs8: Vector[Direction8] = Direction8.values.toVector

/** Immutable grid backed by a `Vector`. Every update returns a new grid; for
  * many updates in a row, use `mutate`, `withMutable`, or `toMutable`.
  *
  * Build with `Grid.parse`, `fromLines`, `fromRows`, `fill`, `tabulate`, or
  * `from`. The constructor is private and checks the shape, so a grid with
  * negative dimensions or the wrong cell count cannot exist.
  *
  * Equality compares dimensions and cells, so grids work as `Set` keys, e.g.
  * for cycle detection.
  */
final case class Grid[T] private (
  rows: Int,
  cols: Int,
  private val grid: Vector[T]
) extends GridLike[T]:
  Grid.requireShape(rows, cols, grid.size)

  override def values: IndexedSeqView[T] = grid.view
  override protected def at(i: Int): T = grid(i)

  /** New grid with one cell replaced. Throws outside the grid. */
  def updated(r: Int, c: Int, value: T): Grid[T] =
    Grid(rows, cols, grid.updated(checkedIndex(r, c), value))
  def updated(p: Position, value: T): Grid[T] =
    updated(p.row, p.col, value)

  /** New grid with one cell replaced by `f(old)`. Throws outside the grid. */
  def updatedWith(r: Int, c: Int)(f: T => T): Grid[T] =
    val i = checkedIndex(r, c)
    Grid(rows, cols, grid.updated(i, f(grid(i))))
  def updatedWith(p: Position)(f: T => T): Grid[T] =
    updatedWith(p.row, p.col)(f)

  def map[U](f: T => U): Grid[U] = Grid(rows, cols, grid.map(f))

  /** `map`, with each cell's position, e.g. to mark cells by distance. */
  def mapWithPosition[U](f: (Position, T) => U): Grid[U] =
    Grid(rows, cols, Vector.tabulate(size)(i => f(position(i), grid(i))))

  /** 90° clockwise: the left column becomes the top row. Swaps `rows` and
    * `cols`.
    */
  def turnRight: Grid[T] =
    Grid.tabulate(cols, rows)(p => at(index(rows - 1 - p.col, p.row)))

  /** 90° counter-clockwise: the right column becomes the top row. Swaps `rows`
    * and `cols`.
    */
  def turnLeft: Grid[T] =
    Grid.tabulate(cols, rows)(p => at(index(p.col, cols - 1 - p.row)))

  /** 180°: the row-major cells reversed. */
  def turnAround: Grid[T] = Grid(rows, cols, grid.reverse)

  /** Mirror left ↔ right: each row reversed. */
  def flipLeftRight: Grid[T] =
    Grid.tabulate(rows, cols)(p => at(index(p.row, cols - 1 - p.col)))

  /** Mirror top ↔ bottom: row order reversed. */
  def flipUpDown: Grid[T] =
    Grid.tabulate(rows, cols)(p => at(index(rows - 1 - p.row, p.col)))

  /** Mirror across the main diagonal: row r becomes column r. Swaps `rows` and
    * `cols`.
    */
  def transpose: Grid[T] =
    Grid.tabulate(cols, rows)(p => at(index(p.col, p.row)))

  /** All 8 rotations and mirror images, in `Point.orientations` order: 4 right
    * turns of the original, then 4 of `flipLeftRight`. Symmetric grids repeat;
    * add `.distinct` if that matters.
    */
  def orientations: Seq[Grid[T]] =
    for
      flipped <- Seq(false, true)
      turns <- 0 until 4
    yield Iterate.times(if flipped then flipLeftRight else this, turns)(
      _.turnRight
    )

  /** Independent mutable copy: writes to it never affect this grid. */
  def toMutable(using ClassTag[T]): Grid.Mutable[T] =
    Grid.Mutable.from(rows, cols, grid)

  /** Runs `f` on an independent mutable copy and returns `f`'s result directly,
    * without freezing back to `Grid`. This grid is unchanged.
    * {{{
    * val loops = candidates.count: wall =>
    *   g.withMutable { m => m(wall) = '#'; causesLoop(m) }
    * }}}
    */
  def withMutable[R](using ClassTag[T])(f: Grid.Mutable[T] => R): R =
    f(toMutable)

  /** Batch edit: runs `f` on a mutable copy and returns the result frozen. This
    * grid is unchanged.
    * {{{
    * val opened = g.mutate { m =>
    *   for p <- doors do m(p) = '.'
    * }
    * }}}
    */
  def mutate(using ClassTag[T])(f: Grid.Mutable[T] => Unit): Grid[T] =
    withMutable: g =>
      f(g)
      g.freeze

end Grid

object Grid:
  private def requireSize(rows: Int, cols: Int): Unit =
    require(rows >= 0 && cols >= 0, s"negative size ${rows}x$cols")

  /** Run by both constructors: no grid with a bad shape can exist. */
  private def requireShape(rows: Int, cols: Int, cells: Int): Unit =
    requireSize(rows, cols)
    require(cells == rows * cols, s"expected ${rows * cols} cells, got $cells")

  /** Builds from cells in row-major order. Accepts any collection; a `Vector`
    * is used as is, without copying. Throws if the count is not `rows * cols`.
    */
  def from[T](rows: Int, cols: Int, grid: IterableOnce[T]): Grid[T] =
    Grid(rows, cols, Vector.from(grid))

  /** Builds from nested rows: `Seq[Seq[T]]`, `List[Vector[T]]`, iterators, and
    * so on. Every row must have the same length.
    */
  def fromRows[T](rows: IterableOnce[IterableOnce[T]]): Grid[T] =
    val rs = rows.iterator.map(Vector.from).toVector
    val cols = rs.headOption.fold(0)(_.size)
    require(rs.forall(_.size == cols), "ragged rows")
    from(rs.size, cols, rs.flatten)

  /** `Array[Array[T]]` needs its own overload: an inner `Array` is not an
    * `IterableOnce`, and Scala does not convert nested elements implicitly.
    */
  def fromRows[T](rows: Array[Array[T]]): Grid[T] =
    fromRows(rows.iterator.map(_.iterator))

  /** Evaluates `value` once per cell. */
  def fill[T](rows: Int, cols: Int)(value: => T): Grid[T] =
    requireSize(rows, cols)
    Grid(rows, cols, Vector.fill(rows * cols)(value))

  /** Each cell is `f(its position)`. */
  def tabulate[T](rows: Int, cols: Int)(f: Position => T): Grid[T] =
    requireSize(rows, cols)
    Grid(
      rows,
      cols,
      Vector.tabulate(rows * cols)(i => f(Position(i / cols, i % cols)))
    )

  private def checkedLines(
    lines: IterableOnce[String]
  ): (Vector[String], Int, Int) =
    val ls = Vector.from(lines)
    val rows = ls.size
    val cols = ls.headOption.fold(0)(_.length)
    require(ls.forall(_.length == cols), "ragged lines")
    (ls, rows, cols)

  private def trimmedLines(text: String): Vector[String] =
    val all = text.linesIterator.toVector
    all.take(all.lastIndexWhere(_.nonEmpty) + 1)

  /** One row per line, each `Char` mapped by `f`. Accepts `Input.lines`
    * directly. Throws on ragged lines; trailing blank lines are not dropped
    * here, use `parse` for raw text.
    */
  def fromLines[T](lines: IterableOnce[String])(f: Char => T): Grid[T] =
    val (ls, rows, cols) = checkedLines(lines)
    from(rows, cols, ls.flatMap(_.map(f)))

  def fromLines(lines: IterableOnce[String]): Grid[Char] =
    fromLines(lines)(identity[Char])

  /** Parses a newline-separated block. Handles `\r\n` and drops trailing blank
    * lines. Spaces inside lines are kept as cells.
    */
  def parse[T](text: String)(f: Char => T): Grid[T] =
    fromLines(trimmedLines(text))(f)

  def parse(text: String): Grid[Char] =
    parse(text)(identity[Char])

  /** Mutable grid backed by an `Array`; `ClassTag` keeps `Char` and `Int` cells
    * unboxed. Same read API as `Grid`, plus in-place writes: `m(p) = value`.
    *
    * Equality is by reference, like `Array`; compare contents with `freeze`.
    * Turns and flips are not available in place, since they can change the
    * shape: use `m.freeze.turnRight.toMutable`.
    */
  final class Mutable[T] private (val rows: Int, val cols: Int, grid: Array[T])
      extends GridLike[T]:
    Grid.requireShape(rows, cols, grid.length)

    override def values: IndexedSeqView[T] = grid.view
    override protected def at(i: Int): T = grid(i)

    /** Enables `m(r, c) = value`. Throws outside the grid. */
    def update(r: Int, c: Int, value: T): Unit =
      grid(checkedIndex(r, c)) = value

    /** Enables `m(p) = value`. Throws outside the grid. */
    def update(p: Position, value: T): Unit =
      update(p.row, p.col, value)

    /** Replaces one cell with `f(old)`, e.g. `m.updateWith(p)(_ + 1)`. Throws
      * outside the grid.
      */
    def updateWith(r: Int, c: Int)(f: T => T): Unit =
      val i = checkedIndex(r, c)
      grid(i) = f(grid(i))
    def updateWith(p: Position)(f: T => T): Unit =
      updateWith(p.row, p.col)(f)

    /** Exchanges two cells. Checks both before writing either. */
    def swap(a: Position, b: Position): Unit =
      val i = checkedIndex(a)
      val j = checkedIndex(b)
      val t = grid(i)
      grid(i) = grid(j)
      grid(j) = t

    def mapInPlace(f: T => T): Unit =
      grid.mapInPlace(f)

    /** Evaluates `value` once per cell. */
    def fill(value: => T): Unit =
      grid.indices.foreach(grid(_) = value)

    /** Independent copy: writes to either never affect the other. */
    def copy(): Mutable[T] = Mutable(rows, cols, grid.clone())

    /** Immutable snapshot: later writes to this grid do not affect it. */
    def freeze: Grid[T] = Grid(rows, cols, grid.toVector)
  end Mutable

  /** Same factories as `Grid`. `fill`, `tabulate`, `from`, `fromLines`, and
    * `parse` write straight into an `Array`; `fromRows` goes through `Grid`.
    */
  object Mutable:
    /** Builds from cells in row-major order. Throws if the count is not
      * `rows * cols`.
      */
    def from[T: ClassTag](
      rows: Int,
      cols: Int,
      cells: IterableOnce[T]
    ): Mutable[T] =
      Mutable(rows, cols, Array.from(cells))

    /** Evaluates `value` once per cell. */
    def fill[T: ClassTag](rows: Int, cols: Int)(value: => T): Mutable[T] =
      requireSize(rows, cols)
      Mutable(rows, cols, Array.fill(rows * cols)(value))

    /** Each cell is `f(its position)`. */
    def tabulate[T: ClassTag](rows: Int, cols: Int)(
      f: Position => T
    ): Mutable[T] =
      requireSize(rows, cols)
      Mutable(
        rows,
        cols,
        Array.tabulate(rows * cols)(i => f(Position(i / cols, i % cols)))
      )

    /** See `Grid.fromRows`. */
    def fromRows[T: ClassTag](rows: IterableOnce[IterableOnce[T]]): Mutable[T] =
      Grid.fromRows(rows).toMutable

    /** See `Grid.fromRows`. */
    def fromRows[T: ClassTag](rows: Array[Array[T]]): Mutable[T] =
      Grid.fromRows(rows).toMutable

    /** See `Grid.fromLines`. Writes straight into an `Array` without an
      * intermediate `Grid`.
      */
    def fromLines[T: ClassTag](lines: IterableOnce[String])(
      f: Char => T
    ): Mutable[T] =
      val (ls, rows, cols) = checkedLines(lines)
      val arr = new Array[T](rows * cols)
      var i = 0
      for line <- ls; c <- 0 until cols do
        arr(i) = f(line.charAt(c))
        i += 1
      Mutable(rows, cols, arr)

    def fromLines(lines: IterableOnce[String]): Mutable[Char] =
      fromLines(lines)(identity[Char])

    /** See `Grid.parse`. Writes straight into an `Array` without an
      * intermediate `Grid`.
      */
    def parse[T: ClassTag](text: String)(f: Char => T): Mutable[T] =
      fromLines(trimmedLines(text))(f)

    def parse(text: String): Mutable[Char] =
      parse(text)(identity[Char])

  end Mutable

end Grid

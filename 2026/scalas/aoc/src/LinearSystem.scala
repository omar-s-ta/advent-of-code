import scala.reflect.ClassTag

/** Solves systems of linear equations with any number type that has a
  * `Fractional` and a `ZeroTest`: `Double` for speed, `Rational` for exact
  * answers.
  */
object LinearSystem:
  /** Whether a value counts as 0 during elimination. */
  trait ZeroTest[T]:
    def isZero(x: T): Boolean

  object ZeroTest:
    /** Rounding noise below `1e-9` counts as 0. */
    given ZeroTest[Double] = _.abs < 1e-9

    /** Exact: only 0 is 0. */
    given ZeroTest[Rational] = _.isZero

  /** Coefficients followed by the right-hand side: `2x + y = 5` is
    * `Array(2, 1, 5)`.
    */
  type Row[T] = Array[T]

  /** Coefficients by variable, and the right-hand side: `2x + y = 5` is
    * `Equation(Map("x" -> 2.0, "y" -> 1.0), 5.0)`. A missing variable counts as 0.
    */
  final case class Equation[K, T](coeffs: Map[K, T], rhs: T):
    /** Adds `coeff × variable` to the left-hand side. If `variable` is already
      * there, the coefficients are added: `(2x = 5).plus("x", 1.0)` is
      * `3x = 5`.
      */
    def plus(variable: K, coeff: T)(using num: Fractional[T]): Equation[K, T] =
      copy(
        coeffs.updatedWith(variable): c =>
          Some(num.plus(c.getOrElse(num.zero), coeff))
      )

  object Equation:
    /** `variable = value`: `fixed("x", 5.0)` is `x = 5`. Chain `plus` to add
      * more variables: `fixed("x", 5.0).plus("y", -1.0)` is `x − y = 5`.
      */
    def fixed[K, T](variable: K, value: T)(using
      num: Fractional[T]
    ): Equation[K, T] =
      Equation(Map(variable -> num.one), value)

    /** An equation whose right-hand side is 0: `2X − A − B = 0` is
      * `equalsZero("X" -> 2.0, "A" -> -1.0, "B" -> -1.0)`. A variable listed
      * twice has its coefficients added, like `plus`.
      */
    def equalsZero[K, T](terms: (K, T)*)(using
      num: Fractional[T]
    ): Equation[K, T] =
      Equation(terms.groupMapReduce(_(0))(_(1))(num.plus), num.zero)

  /** What `solve` found.
    *
    * `values` has every variable with exactly one possible value.
    * `undetermined` has every variable that can take many values. A variable in
    * neither set never appeared in any equation.
    */
  final case class Solution[K, T](values: Map[K, T], undetermined: Set[K]):
    /** Every variable has exactly one value: the whole system has one answer.
      */
    def isUnique: Boolean = undetermined.isEmpty

    def get(variable: K): Option[T] = values.get(variable)

    /** The value of `variable`, or an error saying why there isn't one. */
    def apply(variable: K): T =
      values.getOrElse(
        variable,
        throw java.util.NoSuchElementException(
          if undetermined(variable) then s"$variable has no single value"
          else s"$variable is not in any equation"
        )
      )

    /** `variable`'s value as a whole number: `None` if it's undetermined or a
      * fraction. Only for exact `Rational` solutions: with `Double`, rounding
      * during solving makes "is it whole?" unreliable.
      */
    def whole(variable: K)(using ev: T <:< Rational): Option[BigInt] =
      get(variable).flatMap(ev(_).toWhole)

    /** Every determined value as a whole number, or `None` if any is a
      * fraction. Undetermined variables are ignored. Only for exact `Rational`
      * solutions.
      */
    def wholeValues(using ev: T <:< Rational): Option[Map[K, BigInt]] =
      Option.when(values.values.forall(ev(_).isWhole)):
        values.view.mapValues(ev(_).num).toMap

  /** Finds every variable that has exactly one possible value.
    *
    * A variable is determined when it has the same value in every solution of
    * the system. Variables that can take many values are left out: `x − y = 3`
    * alone determines nothing, and adding `z = 5` determines `z`. See
    * `Solution`.
    *
    * `None` only when the equations contradict each other (no solution at all).
    */
  def solve[K, T: Fractional: ZeroTest: ClassTag](
    equations: Seq[Equation[K, T]]
  ): Option[Solution[K, T]] =
    val vars = equations.iterator.flatMap(_.coeffs.keys).distinct.toVector
    val column = vars.zipWithIndex.toMap
    val matrix = equations.iterator
      .map: equation =>
        val row = Array.fill(vars.size + 1)(summon[Fractional[T]].zero)
        equation.coeffs.foreach: (variable, coeff) =>
          row(column(variable)) = coeff
        row(vars.size) = equation.rhs
        row
      .toVector
    Reduced
      .from(vars.size)(matrix)
      .map: reduced =>
        val values = reduced.determined
          .map((col, value) => vars(col) -> value)
          .toMap
        Solution(values, vars.toSet -- values.keySet)

  /** Solves a system of linear equations given as rows, by Gauss-Jordan
    * elimination.
    *
    * Each row is the coefficients followed by the right-hand side. Needs at
    * least as many equations as unknowns; extra equations must agree.
    *
    * `None` when there's no single solution or the rows have different lengths.
    * A single solution means one value for every unknown at once: the whole
    * system has exactly one answer.
    */
  def solveMatrix[T: Fractional: ZeroTest: ClassTag](
    matrix: IndexedSeq[Row[T]]
  ): Option[Vector[T]] =
    val unknowns = matrix.headOption.fold(0)(_.length - 1)
    val wellFormed = unknowns >= 0 && matrix.forall(_.length == unknowns + 1)
    Option
      .when(wellFormed)(matrix.toVector)
      .flatMap(Reduced.from(unknowns))
      .map(_.determined)
      .filter(_.size == unknowns)
      .map(_.map(_(1)))

  /** Rows during and after Gauss-Jordan elimination.
    *
    * The first `pivotCols.size` rows are pivot rows: row `r` has a 1 in column
    * `pivotCols(r)` and 0 in every other pivot column. The remaining rows are
    * leftovers, with every coefficient 0.
    */
  private final case class Reduced[T: Fractional: ZeroTest: ClassTag](
    matrix: Vector[Row[T]],
    pivotCols: Vector[Int]
  ):
    private val num = summon[Fractional[T]]

    private def isZero(x: T): Boolean = summon[ZeroTest[T]].isZero(x)

    /** Where the next pivot goes: rows above it are already pivot rows. */
    private def nextRow: Int = pivotCols.size

    /** Every leftover row says `0 = 0`, not `0 = nonzero`. */
    def noContradictions: Boolean =
      matrix.drop(nextRow).forall(row => isZero(row.last))

    /** `(column, value)` for each pivot row with no free variable left in it.
      */
    def determined: Vector[(Int, T)] =
      pivotCols.zipWithIndex.collect:
        case (col, r) if onlyPivot(matrix(r), col) => col -> matrix(r).last

    /** Pivots on `col` using a row that has no pivot yet: scales it so `col` is
      * 1, moves it to `nextRow`, and clears `col` in every other row. If no
      * such row has a nonzero entry in `col`, the column is free and nothing
      * changes.
      */
    def eliminate(col: Int): Reduced[T] =
      (nextRow until matrix.size)
        .maxByOption(i => num.abs(matrix(i)(col))) match
        case Some(best) if !isZero(matrix(best)(col)) =>
          val pivotValue = matrix(best)(col)
          val pivot = matrix(best).map(num.div(_, pivotValue))
          val swapped =
            matrix.updated(best, matrix(nextRow)).updated(nextRow, pivot)
          val cleared = swapped.zipWithIndex.map: (row, i) =>
            val factor = row(col)
            // pivot, or already clear
            if i == nextRow || isZero(factor) then row
            else
              Array.tabulate(row.length): j =>
                num.minus(row(j), num.times(factor, pivot(j)))
          Reduced(cleared, pivotCols :+ col)
        // free column
        case _ => this

    /** The row's only nonzero coefficient is its pivot at `col`. */
    private def onlyPivot(row: Row[T], col: Int): Boolean =
      row.indices.init.forall(j => j == col || isZero(row(j)))

  private object Reduced:
    /** Gauss-Jordan elimination over the first `unknowns` columns, skipping
      * columns without a pivot (free variables). `None` on a contradiction.
      */
    def from[T: Fractional: ZeroTest: ClassTag](unknowns: Int)(
      matrix: Vector[Row[T]]
    ): Option[Reduced[T]] =
      val reduced =
        (0 until unknowns).foldLeft(Reduced(matrix, Vector.empty))(
          _.eliminate(_)
        )
      Option.when(reduced.noContradictions)(reduced)

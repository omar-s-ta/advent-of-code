object LinearSystem:
  private val Eps = 1e-9

  /** Coefficients followed by the right-hand side: `2x + y = 5` is
    * `Array(2, 1, 5)`.
    */
  type Row = Array[Double]

  /** Coefficients by variable, and the right-hand side: `2x + y = 5` is
    * `Map("x" -> 2.0, "y" -> 1.0) -> 5.0`. A missing variable counts as 0.
    */
  type Equation[K] = (Map[K, Double], Double)

  /** Solves a system of linear equations with named variables.
    *
    * Needs at least as many equations as variables; extra equations must agree.
    * `None` when there's no single solution.
    */
  def solve[K](equations: Seq[Equation[K]]): Option[Map[K, Double]] =
    val vars = equations.flatMap((lhs, _) => lhs.keys).distinct
    val matrix = equations.toVector.map: (coeffs, rhs) =>
      (vars.map(coeffs.getOrElse(_, 0.0)) :+ rhs).toArray
    solveMatrix(matrix).map(vars.zip(_).toMap)

  /** Solves a system of linear equations by Gaussian elimination.
    *
    * Each row is the coefficients followed by the right-hand side. Needs at
    * least as many equations as unknowns; extra equations must agree.
    *
    * `None` when there's no single solution or the rows have different lengths.
    */
  def solveMatrix(matrix: Vector[Row]): Option[Vector[Double]] =
    val unknowns = matrix.headOption.fold(0)(_.length - 1)
    val wellFormed = unknowns >= 0
      && matrix.size >= unknowns
      && matrix.forall(_.length == unknowns + 1)
    (0 until unknowns)
      .foldLeft(Option.when(wellFormed)(matrix)): (matrix, col) =>
        matrix.flatMap(eliminateBelow(col))
      .filter(_.drop(unknowns).forall(_.last.abs < Eps))
      .map(matrix => backSubstitute(matrix.take(unknowns)))

  /** Clears `col` in every row below the pivot */
  private def eliminateBelow(col: Int)(
    matrix: Vector[Row]
  ): Option[Vector[Row]] =
    val best = (col until matrix.size).maxBy(matrix(_)(col).abs)
    val pivot = matrix(best)
    Option.when(pivot(col).abs >= Eps):
      val swapped = matrix.updated(best, matrix(col)).updated(col, pivot)
      swapped.zipWithIndex.map: (row, i) =>
        if i <= col then row
        else
          val factor = row(col) / pivot(col)
          Array.tabulate(row.length)(j => row(j) - factor * pivot(j))

  /** Solves a triangular grid from the bottom row up */
  private def backSubstitute(matrix: Vector[Row]): Vector[Double] =
    matrix.zipWithIndex.foldRight(Vector.empty[Double]):
      case ((row, i), solved) =>
        val known =
          row.slice(i + 1, row.length - 1).lazyZip(solved).map(_ * _).sum
        ((row.last - known) / row(i)) +: solved

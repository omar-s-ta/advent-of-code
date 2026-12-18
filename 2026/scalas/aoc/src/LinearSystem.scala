object LinearSystem:
  private val Eps = 1e-9

  /** Coefficients followed by the right-hand side: `2x + y = 5` is
    * `Array(2, 1, 5)`.
    */
  type Row = Array[Double]

  /** Coefficients by variable, and the right-hand side: `2x + y = 5` is
    * `Equation(Map("x" -> 2.0, "y" -> 1.0), 5.0)`. A missing variable counts as 0.
    */
  final case class Equation[K](coeffs: Map[K, Double], rhs: Double):
    /** Adds `coeff × variable` to the left-hand side. If `variable` is already
      * there, the coefficients are added: `(2x = 5).plus("x", 1.0)` is
      * `3x = 5`.
      */
    def plus(variable: K, coeff: Double): Equation[K] =
      copy(coeffs.updatedWith(variable)(c => Some(c.getOrElse(0.0) + coeff)))

  object Equation:
    /** `variable = value`: `fixed("x", 5.0)` is `x = 5`. Chain `plus` to add
      * more variables: `fixed("x", 5.0).plus("y", -1.0)` is `x − y = 5`.
      */
    def fixed[K](variable: K, value: Double): Equation[K] =
      Equation(Map(variable -> 1.0), value)

    /** An equation whose right-hand side is 0: `2X − A − B = 0` is
      * `equalsZero("X" -> 2.0, "A" -> -1.0, "B" -> -1.0)`. A variable listed
      * twice has its coefficients added, like `plus`.
      */
    def equalsZero[K](terms: (K, Double)*): Equation[K] =
      Equation(terms.groupMapReduce(_(0))(_(1))(_ + _), 0.0)

  /** Solves a system of linear equations with named variables.
    *
    * Needs at least as many equations as variables; extra equations must agree.
    * `None` when there's no single solution.
    */
  def solve[K](equations: Seq[Equation[K]]): Option[Map[K, Double]] =
    val vars = equations.flatMap(_.coeffs.keys).distinct
    val matrix = equations.toVector.map:
      case Equation(coeffs, rhs) =>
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

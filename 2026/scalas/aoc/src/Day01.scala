object Day01 extends Day:
  type Output = Long

  def solveOne(input: Input): Output =
    solve(input)(using Ordering.Int.reverse)

  def solveTwo(input: Input): Output =
    solve(input)

  private def solve(input: Input)(using ordering: Ordering[Int]): Output =
    val freq = input.nonEmptyLines
      .map(_.toInt)
      .toList
      .groupMapReduce(identity)(_ => 1)(_ + _)

    freq.keys.toList.sorted
      .sortBy(freq)
      .take(3)
      .map(_.toLong)
      .product

  @main def runDay01: Unit = run("day01.txt")

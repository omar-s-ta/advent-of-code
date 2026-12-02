object Day01:
  def solve(input: String)(using ordering: Ordering[Int]): Long =
    val freq = input.linesIterator
      .filter(_.nonEmpty)
      .map(_.trim.toInt)
      .toList
      .groupMapReduce(identity)(_ => 1)(_ + _)

    freq.keys.toList.sorted
      .sortBy(freq)
      .take(3)
      .map(_.toLong)
      .product

  @main def runDay01: Unit =
    val input = Input.read("day01.txt")
    println(s"part one: ${solve(input)(using Ordering.Int.reverse)}")
    println(s"part two: ${solve(input)}")

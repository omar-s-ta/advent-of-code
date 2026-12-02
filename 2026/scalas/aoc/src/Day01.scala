object Day01:
  enum Order(val ordering: Ordering[Int]):
    case LeastCommon extends Order(Ordering.Int)
    case MostCommon extends Order(Ordering.Int.reverse)

  def solve(input: String, order: Order): Long =
    val freq = input.linesIterator
      .filter(_.nonEmpty)
      .map(_.trim.toInt)
      .toList
      .groupMapReduce(identity)(_ => 1)(_ + _)

    freq.keys.toList.sorted
      .sortBy(freq)(using order.ordering)
      .take(3)
      .map(_.toLong)
      .product

  @main def runDay01: Unit =
    val input = Input.read("day01.txt")
    println(s"part one: ${solve(input, Order.MostCommon)}")
    println(s"part one: ${solve(input, Order.LeastCommon)}")

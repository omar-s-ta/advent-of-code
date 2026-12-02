object Day01:
  enum Order:
    case LeastCommon
    case MostCommon

  def solve(input: String, order: Order): Long =
    val freq = input.linesIterator
      .filter(_.nonEmpty)
      .map(_.trim.toInt)
      .toList
      .groupMapReduce(identity)(_ => 1)(_ + _)

    val indices = freq.keys.toList.sorted
    val sorted = order match
      case Order.LeastCommon => indices.sortBy(i => freq(i))
      case Order.MostCommon  => indices.sortBy(i => -freq(i))

    sorted.take(3).map(_.toLong).product

  @main def runDay01: Unit =
    val input = Input.read("day01.txt")
    println(s"part one: ${solve(input, Order.MostCommon)}")
    println(s"part one: ${solve(input, Order.LeastCommon)}")

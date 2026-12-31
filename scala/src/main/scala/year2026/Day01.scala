package year2026

import elven.all.*

object Day01 extends Day:
  type OutputOne = Long
  type OutputTwo = Long

  def solveOne(input: Input): OutputOne =
    solve(input)(using Ordering.Int.reverse)

  def solveTwo(input: Input): OutputTwo =
    solve(input)

  private def solve(input: Input)(using ordering: Ordering[Int]): Long =
    val freq = input.nonEmptyLines.groupMapReduce(_.toInt)(_ => 1)(_ + _)

    freq.keys.toList.sorted
      .sortBy(freq)
      .take(3)
      .map(_.toLong)
      .product

  @main def runDay01: Unit = run("year2026/day01.txt")

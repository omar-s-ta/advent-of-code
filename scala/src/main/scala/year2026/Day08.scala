package year2026

import elven.all.*
import scala.annotation.tailrec

object Day08 extends Day:
  type OutputOne = String
  type OutputTwo = String

  def solveOne(input: Input): OutputOne =
    val (seed, start, size) = input.parse
    val from = start - 1
    Iterator
      .iterate((seed, 1)): (s, n) =>
        (s + s.slice(n - 1, 2 * n - 1).reverse, n + 1)
      .find((s, _) => s.length >= from + size)
      .get(0)
      .slice(from, from + size)

  case class Seeder(
    private val seed: String,
    private val start: Long,
    private val wantedSize: Int
  ):
    private val size = seed.size.toLong

    def result: String =
      (start - 1 until start - 1 + wantedSize).map(valueAt).mkString

    /* abcdeacbedccaed
     * 000001223334444
     *
     * Before step k the string has length:
     *   B(k) = seed_len + triangular(k - 1)
     *   k covers [B(k), B(k + 1))
     *
     * 0-based index of i in the appended portion:
     *   j = i - seed_len
     *
     * triangular(k - 1) <= j < triangular(k)
     */
    private def triangular(n: Long): Long = n * (n + 1) / 2

    private def findK(j: Long): Long =
      @tailrec
      def adjust(k: Long): Long =
        if triangular(k) <= j then adjust(k + 1)
        else if triangular(k - 1) > j then adjust(k - 1)
        else k
      adjust(((1.0 + math.sqrt(1.0 + 8.0 * j)) / 2.0).toLong)

    @tailrec
    private def valueAt(i: Long): Char =
      if i < size then seed(i.toInt)
      else
        val j = i - size
        val k = findK(j)
        val offsetInK = j - triangular(k - 1)
        valueAt(2 * k - 2 - offsetInK)

  end Seeder

  private val PartTwoOffset = 100_000_000_000_000L

  def solveTwo(input: Input): OutputTwo =
    val (seed, start, size) = input.parse
    Seeder(seed, start.toLong + PartTwoOffset, size).result

  extension (input: Input)
    def parse: (String, Int, Int) =
      input.nonEmptyLines match
        case Vector(
              s"Seed: $seed",
              s"Password start: $start",
              s"Password length: $size"
            ) =>
          (seed, start.toInt, size.toInt)
        case other => throw IllegalArgumentException(s"bad input: $other")
  end extension

  @main def runDay08: Unit = run("year2026/day08.txt")
end Day08

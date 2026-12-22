import scala.annotation.tailrec

object Day08 extends Day:
  type OutputOne = String
  type OutputTwo = String

  case class NaiveSeeder(
    private val seed: String,
    private val start: Int,
    private val wantedSize: Int
  ) extends Iterator[String]:
    private var n = 1
    private val value = StringBuilder(seed)

    override def hasNext: Boolean =
      value.length < start - 1 + wantedSize

    override def next(): String =
      val str = value.slice(n - 1, 2 * n - 1)
      n += 1
      value ++= str.reverseInPlace()
      value.toString

    def result: String =
      value.slice(start.toInt - 1, start.toInt - 1 + wantedSize).toString

  end NaiveSeeder

  def solveOne(input: Input): OutputOne =
    val (seed, start, size) = input.parse
    val seeder = NaiveSeeder(seed, start, size)
    seeder.foreach(_ => ())
    seeder.result

  case class Seeder(
    private val seed: String,
    private val start: Int,
    private val wantedSize: Int
  ):
    private val offsetted = 100_000_000_000_000L + start.toLong

    def result: String =
      (offsetted - 1 until offsetted - 1 + wantedSize).map(valueAt).mkString

    /* abcdeacdedccaed
     * 000001223334444
     *
     * Before step k the string has length:
     *  B(k) = seed_len + (k(k-1))/2
     *  k covers [B(k), B(k+1))
     *
     * 0-based index of i in k-th step
     *  j = i - seed_len,
     *
     * k(k-1)/2 <= j < k(k+1)/2
     */
    private def findK(j: Long): Long =
      @tailrec
      def adjust(k: Long): Long =
        if k * (k + 1) / 2 <= j then adjust(k + 1)
        else if k * (k - 1) / 2 > j then adjust(k - 1)
        else k
      adjust(((1.0 + math.sqrt(1.0 + 8.0 * j)) / 2.0).toLong)

    @tailrec
    private def valueAt(i: Long): Char =
      val size = seed.length.toLong
      if i < size then seed(i.toInt)
      else
        val j = i - size
        val k = findK(j)
        val offsetInK = j - ((k * (k - 1)) / 2)
        valueAt(2 * k - 2 - offsetInK)

  end Seeder

  def solveTwo(input: Input): OutputTwo =
    val (seed, start, size) = input.parse
    Seeder(seed, start, size).result

  extension (input: Input)
    def parse: (String, Int, Int) =
      val lines = input.nonEmptyLines
      val seed = lines.next().split(' ').last
      val start = lines.next().split(' ').last.toInt
      val size = lines.next().split(' ').last.toInt
      (seed, start, size)
  end extension

  @main def runDay08: Unit = run("day08.txt")

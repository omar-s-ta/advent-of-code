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
      value.slice(start - 1, start - 1 + wantedSize).toString

  end NaiveSeeder

  def solveOne(input: Input): OutputOne =
    val seeder = input.parse
    seeder.foreach(_ => ())
    seeder.result

  def solveTwo(input: Input): OutputTwo = ""

  extension (input: Input)
    def parse: NaiveSeeder =
      val lines = input.nonEmptyLines
      val seed = lines.next().split(' ').last
      val start = lines.next().split(' ').last.toInt
      val size = lines.next().split(' ').last.toInt
      NaiveSeeder(seed, start, size)
  end extension

  @main def runDay08: Unit = run("day08.txt")

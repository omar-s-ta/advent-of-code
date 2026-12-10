import scala.collection.mutable

object Day06 extends Day:
  type Output = Int

  def solveOne(input: Input): Output =
    val freq = mutable.HashMap.empty[Int, Int]
    input.lines.foreach: str =>
      val dash = str.indexOf('-')
      val id = str.substring(0, dash).toInt
      str
        .substring(dash + 1)
        .split(',')
        .map(_.toInt)
        .foreach: light =>
          freq(id) = freq.getOrElseUpdate(id, 0) + 1
          freq(light) = freq.getOrElseUpdate(light, 0) + 1

    freq.toList.maxBy(_(1)).apply(0)

  def solveTwo(input: Input): Output =
    0

  @main def runDay06: Unit = run("day06.txt")

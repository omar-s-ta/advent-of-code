package year2026

import elven.all.*

object Day02 extends Day:
  type OutputOne = Long
  type OutputTwo = Long

  val N = Color.values.length

  enum Color(val ch: Char):
    case Red extends Color('r')
    case Orange extends Color('o')
    case Yellow extends Color('y')
    case Green extends Color('g')
    case Blue extends Color('b')
    case Violet extends Color('v')

    def distance(other: Color): Int =
      (other.ordinal + N - ordinal) % N

  object Color:
    private val byChar: Map[Char, Color] =
      values.map(color => color.ch -> color).toMap

    def apply(ch: Char): Option[Color] =
      byChar.get(ch)

  case class Robot(color: Color, walked: Long):
    def walkTo(other: Color): Robot =
      val diff = color.distance(other)
      copy(color = other, walked = walked + (if diff == 0 then N else diff))

  object Robot:
    val Init: Robot = Robot(Color.Red, 0)

  private def colors(program: String): Seq[Color] =
    program.flatMap(Color(_))

  def solveOne(input: Input): OutputOne =
    colors(input.raw)
      .foldLeft(Robot.Init): (robot, nextColor) =>
        robot.walkTo(nextColor)
      .walked

  def solveTwo(input: Input): OutputTwo =
    val all = colors(input.raw)
    val distinct = all.toSet
    val path = Color.Red :: (distinct - Color.Red).toList.sortBy(-_.ordinal)
    val transitions = path.zip(path.tail).map((f, t) => f.distance(t)).sum
    N * (1 + all.size - distinct.size) + transitions

  @main def runDay02: Unit = run("year2026/day02.txt")
end Day02

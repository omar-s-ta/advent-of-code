object Day02:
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
      copy(color = other, walked = walked + (if (diff == 0) N else diff))

    def toFurthest(colors: List[Color]): Robot =
      val furthest = colors.maxBy(color.distance)
      copy(color = furthest, walked = walked + color.distance(furthest))

  object Robot:
    val Init: Robot = Robot(Color.Red, 0)

  private def colors(program: String): Seq[Color] =
    program.flatMap(Color(_))

  def solveOne(program: String): Long =
    colors(program)
      .foldLeft(Robot.Init): (robot, nextColor) =>
        robot.walkTo(nextColor)
      .walked

  def solveTwo(program: String): Long =
    val all = colors(program)
    val distinct = all.toSet
    val path = Color.Red :: (distinct - Color.Red).toList.sortBy(-_.ordinal)
    val transitions = path.zip(path.tail).map((f, t) => f.distance(t)).sum
    N * (1 + all.size - distinct.size) + transitions

  @main def runDay02: Unit =
    val input = Input.read("day02.txt")
    println(s"part one: ${solveOne(input)}")
    println(s"part two: ${solveTwo(input)}")

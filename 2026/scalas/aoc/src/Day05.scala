object Day05:
  val N = 10000

  def solveOne(input: String): Int =
    val buttons = input.stripTrailing.split(' ').toSeq
    Search.bfs(0, Some(3))(n => buttons.map(_.parse(n))).keys.sum

  def solveTwo(input: String): Int =
    val buttons = input.stripTrailing.split(' ').toSeq
    Search
      .bfs(0): n =>
        buttons.map(_.parse(n)).filter(_ < N)
      .keys
      .sum

  extension (command: String)
    def parse(n: Int): Int =
      val cmd = command.tail.stripSuffix("]")
      cmd.head match
        case 'o'                           => n.toOctalString.toInt
        case 'b'                           => n / 10
        case '*'                           => n * cmd.tail.toInt
        case '/'                           => n / cmd.tail.toInt
        case d if ('0' to '9').contains(d) =>
          if cmd.contains('>') then n.toString.replace(d, cmd.last).toInt
          else n * 10 + cmd.toInt
        case _ => n

  @main def runDay05: Unit =
    val input = Input.read("day05.txt")
    println(s"part one: ${solveOne(input)}")
    println(s"part two: ${solveTwo(input)}")

object Day05 extends Day:
  type OutputOne = Int
  type OutputTwo = Int

  val N = 10000

  def solveOne(input: Input): OutputOne =
    val buttons = input.asLine.split(' ').toSeq
    Search.bfs(0, Some(3))(n => buttons.map(_.parse(n))).keys.sum

  def solveTwo(input: Input): OutputTwo =
    val buttons = input.asLine.split(' ').toSeq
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

  @main def runDay05: Unit = run("day05.txt")

trait Day:
  type Output
  def solveOne(input: Input): Output
  def solveTwo(input: Input): Output

  def run(resourceName: String): Unit =
    val input = Input.Real(resourceName)
    println(s"part one: ${solveOne(input)}")
    println(s"part two: ${solveTwo(input)}")

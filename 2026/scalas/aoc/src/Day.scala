trait Day:
  type OutputOne
  type OutputTwo
  def solveOne(input: Input): OutputOne
  def solveTwo(input: Input): OutputTwo

  def run(resourceName: String): Unit =
    val input = Input.Real(resourceName)
    println(s"part one: ${solveOne(input)}")
    println(s"part two: ${solveTwo(input)}")

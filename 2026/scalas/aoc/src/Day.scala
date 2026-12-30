/** Two-part Advent of Code solution runner. */
trait Day:
  type OutputOne
  type OutputTwo

  def solveOne(input: Input): OutputOne
  def solveTwo(input: Input): OutputTwo

  /** Warms file I/O once, then runs and prints each part with wall-clock ms. */
  def run(resourceName: String): Unit =
    val input = Input.Real(resourceName)
    val _ = input.nonEmptyLines
    val (one, msOne) = timed(solveOne(input))
    println(f"part one: $one ($msOne%.2f ms)")
    val (two, msTwo) = timed(solveTwo(input))
    println(f"part two: $two ($msTwo%.2f ms)")

  private def timed[A](body: => A): (A, Double) =
    val start = System.nanoTime()
    val result = body
    (result, (System.nanoTime() - start) / 1e6)

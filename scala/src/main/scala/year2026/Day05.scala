package year2026

import elven.all.*
import Parser.*

object Day05 extends Day:
  type OutputOne = Int
  type OutputTwo = Int

  private val N = 10000

  private val button: Parser[Int => Int] =
    val oct = string("oct").as((n: Int) => n.toOctalString.toInt)
    val bksp = string("bksp").as((n: Int) => n / 10)
    val prod = (char('*') *> int).map(k => (_: Int) * k)
    val div = (char('/') *> int).map(k => (_: Int) / k)
    val change = ((digit <* string("->")) ** digit).map: (f, t) =>
      (n: Int) => n.toString.replace(f, t).toInt
    val add = int.map(k => (_: Int) * 10 + k)
    val body = oct | bksp | prod | div | change | add
    body.between(char('['), char(']'))

  private val program: Parser[Vector[Int => Int]] =
    button.sep1(spaces1)

  def solveOne(input: Input): OutputOne =
    val buttons = program.unsafeRun(input.raw)
    Search.bfs(0, Some(3))(n => buttons.map(_(n))).keys.sum

  def solveTwo(input: Input): OutputTwo =
    val buttons = program.unsafeRun(input.raw)
    Search
      .bfs(0): n =>
        buttons.map(_(n)).filter(_ < N)
      .keys
      .sum

  @main def runDay05: Unit = run("year2026/day05.txt")
end Day05

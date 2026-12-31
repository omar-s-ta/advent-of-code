package year2026

import elven.all.*
import LinearSystem.*

object Day07 extends Day:
  type OutputOne = Vec2
  type OutputTwo = Vec2

  enum Expr:
    case At(position: Vec2)
    case From(offset: Vec2, from: String)
    case Between(a: String, b: String)

    def eval(exprs: Map[String, Expr]): Vec2 =
      this match
        case At(position)       => position
        case From(offset, from) => offset + exprs(from).eval(exprs)
        case Between(a, b)      => (exprs(a).eval(exprs) + exprs(b).eval(exprs)) / 2

    def equation(
      variable: String,
      axis: Vec2 => Double
    ): Equation[String, Double] =
      this match
        case At(position) =>
          Equation.fixed(variable, axis(position))
        case From(offset, from) =>
          Equation.fixed(variable, axis(offset)).plus(from, -1)
        case Between(a, b) =>
          Equation.equalsZero(variable -> 2, a -> -1, b -> -1)

  def solveOne(input: Input): OutputOne =
    val exprs = input.nonEmptyLines.map(_.asExpr).toMap
    exprs("SHOVEL").eval(exprs)

  def solveTwo(input: Input): OutputTwo =
    val wanted = input.pick("SHOVEL", "X")
    val exprs = input.nonEmptyLines.map(_.asExpr)
    def solveAxis(axis: Vec2 => Double): Double =
      val solutions = LinearSystem
        .solve(exprs.map((variable, expr) => expr.equation(variable, axis)))
        .getOrElse(throw IllegalStateException("contradiction exists"))
      solutions(wanted)

    Vec2(solveAxis(_.x), solveAxis(_.y))

  extension (string: String)
    def asExpr: (String, Expr) =
      string match
        case s"$variable is at ${AsInt(x)},${AsInt(y)}" =>
          variable -> Expr.At(Vec2(x, y))
        case s"$variable is ${AsInt(x)},${AsInt(y)} from $from" =>
          variable -> Expr.From(Vec2(x, y), from)
        case s"$variable is between $a and $b" =>
          variable -> Expr.Between(a, b)
        case _ => throw IllegalArgumentException(s"bad line: $string")

  object AsInt:
    def unapply(string: String): Option[Int] = string.toIntOption

  @main def runDay07: Unit = run("year2026/day07.txt")
end Day07

object Day07 extends Day:
  type OutputOne = Vec2
  type OutputTwo = Any

  enum Expr:
    case Var(name: String)
    case Lit(value: Vec2)
    case From(distance: Lit, variable: Var)
    case Between(a: Var, b: Var)

    def eval(exprs: Map[String, Expr]): Vec2 =
      this match
        case Var(name)                => exprs(name).eval(exprs)
        case Lit(value)               => value
        case From(distance, variable) =>
          distance.eval(exprs) + variable.eval(exprs)
        case Between(a, b) => (a.eval(exprs) + b.eval(exprs)) / 2

  def solveOne(input: Input): OutputOne =
    val exprs = input.nonEmptyLines.foldLeft(Map.empty[String, Expr])(
      (map, line) => map + line.parse
    )
    exprs("SHOVEL").eval(exprs)

  def solveTwo(input: Input): OutputTwo =
    ???

  extension (string: String)
    def parse: (String, Expr) =
      string match
        case s"$variable is at ${Int(x)},${Int(y)}" =>
          variable -> Expr.Lit(Vec2(x, y))
        case s"$variable is ${Int(x)},${Int(y)} from $other" =>
          variable -> Expr.From(Expr.Lit(Vec2(x, y)), Expr.Var(other))
        case s"$variable is between $a and $b" =>
          variable -> Expr.Between(Expr.Var(a), Expr.Var(b))
        case _ => throw Error("unknown")

  object Int:
    def unapply(string: String): Option[Int] = string.toIntOption

  @main def runDay07: Unit = run("day07.txt")

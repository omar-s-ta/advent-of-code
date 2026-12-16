object Day07 extends Day:
  type OutputOne = Vec2
  type OutputTwo = Vec2

  enum Expr:
    case At(pos: Vec2)
    case From(offset: Vec2, from: String)
    case Between(a: String, b: String)

    def eval(exprs: Map[String, Expr]): Vec2 =
      this match
        case At(position)       => position
        case From(offset, from) => offset + exprs(from).eval(exprs)
        case Between(a, b) => (exprs(a).eval(exprs) + exprs(b).eval(exprs)) / 2

  def solveOne(input: Input): OutputOne =
    val exprs = input.nonEmptyLines.map(_.parse).toMap
    exprs("SHOVEL").eval(exprs)

  def solveTwo(input: Input): OutputTwo =
    ???

  extension (string: String)
    def parse: (String, Expr) =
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

  @main def runDay07: Unit = run("day07.txt")

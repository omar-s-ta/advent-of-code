class ParserSuite extends munit.FunSuite:
  import Parser.*

  test(
    "string and char match at non-zero offsets and backtrack on shared prefix"
  ):
    val arrow = (int <* string("->")) ** int
    assertEquals(arrow.run("0->9"), Right((0, 9)))
    assert((string("->") *> string("->")).run("->99").isLeft)

    // SolParser trap: "[oct]" consumes '[', must still backtrack to "[bksp]"
    val op = string("[oct]") | string("[bksp]")
    assertEquals(op.run("[bksp]"), Right("[bksp]"))
    assertEquals(
      op.run("[bad]"),
      Left(Failure(0, List("'[oct]'", "'[bksp]'")))
    )

  test("int, uint, long, ulong: boundaries, signs, and overflow"):
    assertEquals(int.run("0"), Right(0))
    assertEquals(int.run("-2147483648"), Right(Int.MinValue))
    assertEquals(int.run("2147483647"), Right(Int.MaxValue))
    assertEquals(int.run("2147483648"), Left(Failure.one(10, "32-bit int")))
    assertEquals(int.run("abc"), Left(Failure.one(0, "int")))
    assertEquals(int.run("-abc"), Left(Failure.one(1, "digits")))

    assertEquals(uint.run("42"), Right(42))
    assertEquals(uint.run("-5"), Left(Failure.one(0, "unsigned int")))

    assertEquals(long.run(Long.MinValue.toString), Right(Long.MinValue))
    assertEquals(ulong.run(Long.MaxValue.toString), Right(Long.MaxValue))
    assertEquals(
      ulong.run("99999999999999999999"),
      Left(Failure.one(20, "64-bit long"))
    )

  test("regex matches anchored at current offset without matching later"):
    val p = string("id=") *> regex(raw"[a-z]+\d+".r)
    assertEquals(p.run("id=abc42"), Right("abc42"))
    assertEquals(p.run("id=123abc42"), Left(Failure.one(3, "/[a-z]+\\d+/")))

  test("spaces and token stay on the current line; whitespace crosses lines"):
    val twoOnLine = int.token ** int
    assertEquals(twoOnLine.run("10   \t 20"), Right((10, 20)))
    assert(twoOnLine.run("10\n20").isLeft)
    assertEquals((int <* whitespace1).zip(int).run("10\n  20"), Right((10, 20)))

  test("skipWhile, skipWhile1, takeWhile, takeWhile1, and slice"):
    assertEquals(takeWhile(_.isLetter).runPrefix("123"), Right(("" -> "123")))
    assertEquals(
      takeWhile1("letters")(_.isLetter).runPrefix("123"),
      Left(Failure.one(0, "letters"))
    )
    val span = (char('[') *> int.sep1(char(',')) <* char(']')).slice
    assertEquals(span.run("[1,22,333]"), Right("[1,22,333]"))

  test("run rejects trailing input; runPrefix returns leftover suffix"):
    assertEquals(int.run("12-3"), Left(Failure.one(2, "end of input")))
    assertEquals(int.runPrefix("12-3"), Right((12, "-3")))

  test("or (|) reports furthest failure, and merges ties without duplicates"):
    val p =
      (string("at ") *> int) |
        ((int <* char(',')) ** int).as(0) |
        (string("at ") *> uint)
    // middle branch advances to offset 3 before failing
    assertEquals(p.run("12,oops"), Left(Failure.one(3, "int")))
    // all fail at offset 0; duplicate "'at '" is deduplicated
    assertEquals(p.run("???"), Left(Failure(0, List("'at '", "int"))))

  test("label renames entry failure at start but preserves deeper failure"):
    val point = ((int <* char(',')) ** int).label("point")
    assertEquals(point.run("nope"), Left(Failure.one(0, "point")))
    assertEquals(point.run("10,nope"), Left(Failure.one(3, "int")))

  test("many stops on zero-width match; many1, sep, sep1, listOfN"):
    assertEquals(spaces.many.runPrefix("abc"), Right((Vector.empty, "abc")))
    assertEquals(int.sep(char(',')).run(""), Right(Vector.empty))
    assertEquals(int.sep1(char(',')).run(""), Left(Failure.one(0, "int")))
    assertEquals(int.sep1(char(',')).run("1,2,3"), Right(Vector(1, 2, 3)))

    val chunk =
      (uint <* char(':')).flatMap(n =>
        charWhere("char")(_ => true).listOfN(n).slice
      )
    assertEquals(chunk.many.run("5:hello3:abc"), Right(Vector("hello", "abc")))
    intercept[IllegalArgumentException](digit.listOfN(-1))

  test("foldLeft is left-associative and stacks for precedence + recursion"):
    lazy val expr: Parser[Long] =
      val atom = long.token | expr.between(char('(').token, char(')').token)
      val mulOp =
        char('*').token.as((_: Long) * (_: Long)) |
          char('/').token.as((_: Long) / (_: Long))
      val addOp =
        char('+').token.as((_: Long) + (_: Long)) |
          char('-').token.as((_: Long) - (_: Long))
      atom.foldLeft(mulOp).foldLeft(addOp)

    assertEquals(expr.run("10 - 3 - 2"), Right(5L))
    assertEquals(expr.run("10 - 2 * 3 - 1"), Right(3L))
    assertEquals(expr.run("(10 - 2) * (3 + 1)"), Right(32L))
    assertEquals(
      int.token.foldLeft(char('-').token.as(_ - _)).run("9 - 4 - 1"),
      Right(4)
    )

  test("Failure.format and unsafeRun render line.col and caret"):
    val lines = int.sep1(char('\n'))
    val bad = "10\n20\n3x\n40"
    val ex = intercept[IllegalArgumentException](lines.unsafeRun(bad))
    assertEquals(
      ex.getMessage,
      "3.2 expected end of input\n3x\n ^"
    )
    assertEquals(
      int.run("").left.toOption.get.format(""),
      "1.1 expected int\n\n^"
    )

  test("100k repetitions: many and listOfN are stack-safe"):
    val n = 100_000
    val s = "a" * n
    assertEquals(char('a').many.run(s).map(_.size), Right(n))
    assertEquals(char('a').listOfN(n).run(s).map(_.size), Right(n))

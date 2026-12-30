import scala.annotation.tailrec
import scala.util.matching.Regex

/** Backtracking parser combinators over an immutable `(input, offset)` cursor:
  * zero substring slicing on skipped input, furthest-offset `line.col` caret
  * errors on failure.
  *
  *   - Primitives: `string`, `char`, `charWhere`, `regex`, `int`/`uint`,
  *     `long`/`ulong`, `word`, `spaces`/`whitespace`, `skipWhile*`/`takeWhile*`
  *   - Sequencing: `**` (`zip`), `*>`, `<*`, `between`, `map2`, `flatMap`
  *   - Choice & repetition: `|` (`or`), `opt`, `many`/`many1`, `sep`/`sep1`,
  *     `listOfN`, `foldLeft`
  *   - Running: `run` (`Either[Failure, A]`), `unsafeRun` (throws with caret),
  *     `runPrefix` (returns unparsed remainder)
  */
opaque type Parser[+A] = (String, Int) => Either[Parser.Failure, (A, Int)]

object Parser:

  /** Parse failure at character index `offset` (`0 .. input.length`), listing
    * what would have matched there. Use `format(input)` for a `line.col` + `^`
    * caret message.
    */
  final case class Failure(offset: Int, expected: List[String]):
    /** Keeps the failure further into the input; merges `expected` on ties. */
    def merge(other: Failure): Failure =
      if offset > other.offset then this
      else if other.offset > offset then other
      else Failure(offset, (expected ++ other.expected).distinct)

    /** Formats `line.col expected ...` with the offending line and a `^` caret.
      */
    def format(input: String): String =
      val clamped = offset.max(0).min(input.length)
      val line = (0 until clamped).count(input.charAt(_) == '\n') + 1
      val lineStart =
        if clamped == 0 then 0 else input.lastIndexOf('\n', clamped - 1) + 1
      val lineEnd = input.indexOf('\n', lineStart) match
        case -1 => input.length
        case i  => i
      val col = clamped - lineStart + 1
      val currentLine = input.substring(lineStart, lineEnd)
      val caret = (" " * (col - 1)) + "^"
      s"$line.$col expected ${expected.mkString(" or ")}\n$currentLine\n$caret"

  object Failure:
    def one(offset: Int, expected: String): Failure =
      Failure(offset, List(expected))
  end Failure

  /** Always succeeds with `value` without advancing the cursor. */
  def succeed[A](value: A): Parser[A] = (_, i) => Right(value -> i)

  /** Always fails at the current cursor with `expected`. */
  def fail(expected: String): Parser[Nothing] = (_, i) =>
    Left(Failure.one(i, expected))

  /** Matches literal `s` starting at the current cursor. */
  def string(s: String): Parser[String] = (input, i) =>
    if input.startsWith(s, i) then Right(s -> (i + s.length))
    else Left(Failure.one(i, s"'$s'"))

  /** Matches one character passing `pred`. */
  def charWhere(expected: String)(pred: Char => Boolean): Parser[Char] =
    (input, i) =>
      if i < input.length && pred(input.charAt(i)) then
        Right(input.charAt(i) -> (i + 1))
      else Left(Failure.one(i, expected))

  def char(c: Char): Parser[Char] = charWhere(s"'$c'")(_ == c)

  /** Matches `r` anchored at the current cursor without copying the rest of
    * `input`.
    */
  def regex(r: Regex): Parser[String] = (input, i) =>
    val matcher = r.pattern.matcher(input).region(i, input.length)
    if matcher.lookingAt() then
      Right(input.substring(i, matcher.end()) -> matcher.end())
    else Left(Failure.one(i, s"/$r/"))

  /** Advances past 0 or more matching chars without allocating a substring. */
  def skipWhile(pred: Char => Boolean): Parser[Unit] = (input, i) =>
    var j = i
    while j < input.length && pred(input.charAt(j)) do j += 1
    Right(() -> j)

  /** Advances past 1 or more matching chars without allocating a substring. */
  def skipWhile1(expected: String)(pred: Char => Boolean): Parser[Unit] =
    (input, i) =>
      var j = i
      while j < input.length && pred(input.charAt(j)) do j += 1
      if j > i then Right(() -> j) else Left(Failure.one(i, expected))

  /** Consumes 0 or more matching chars and returns them; never fails. */
  def takeWhile(pred: Char => Boolean): Parser[String] = skipWhile(pred).slice

  /** Consumes 1 or more matching chars and returns them, or fails with
    * `expected`.
    */
  def takeWhile1(expected: String)(pred: Char => Boolean): Parser[String] =
    skipWhile1(expected)(pred).slice

  private val isHSpace: Char => Boolean = c => c == ' ' || c == '\t'
  private val skipDigits: Parser[Unit] = skipWhile1("digits")(_.isDigit)

  val digit: Parser[Char] = charWhere("digit")(_.isDigit)
  val digits: Parser[String] = skipDigits.slice

  /** One or more ASCII/Unicode letters or digits. */
  val word: Parser[String] = takeWhile1("word")(_.isLetterOrDigit)

  /** Horizontal whitespace (`' '` and `'\t'`); never crosses line breaks. */
  val spaces: Parser[Unit] = skipWhile(isHSpace)
  val spaces1: Parser[Unit] = skipWhile1("spaces")(isHSpace)

  /** Any whitespace including newlines. */
  val whitespace: Parser[Unit] = skipWhile(_.isWhitespace)
  val whitespace1: Parser[Unit] = skipWhile1("whitespace")(_.isWhitespace)

  /** Non-negative 32-bit integer (`0 .. Int.MaxValue`). */
  val uint: Parser[Int] =
    digits
      .flatMap(_.toIntOption.map(succeed).getOrElse(fail("32-bit int")))
      .label("unsigned int")

  /** Signed 32-bit integer (`Int.MinValue .. Int.MaxValue`). */
  val int: Parser[Int] =
    (char('-').opt *> skipDigits).slice
      .flatMap(_.toIntOption.map(succeed).getOrElse(fail("32-bit int")))
      .label("int")

  /** Non-negative 64-bit integer (`0 .. Long.MaxValue`). */
  val ulong: Parser[Long] =
    digits
      .flatMap(_.toLongOption.map(succeed).getOrElse(fail("64-bit long")))
      .label("unsigned long")

  /** Signed 64-bit integer (`Long.MinValue .. Long.MaxValue`). */
  val long: Parser[Long] =
    (char('-').opt *> skipDigits).slice
      .flatMap(_.toLongOption.map(succeed).getOrElse(fail("64-bit long")))
      .label("long")

  extension [A](p: Parser[A])
    /** Runs `p` from index 0 and requires the entire `input` to be consumed. */
    def run(input: String): Either[Failure, A] =
      p(input, 0).flatMap: (a, j) =>
        if j == input.length then Right(a)
        else Left(Failure.one(j, "end of input"))

    /** `run`, throwing `IllegalArgumentException` with a `line.col` caret on
      * failure.
      */
    def unsafeRun(input: String): A =
      p.run(input) match
        case Right(a) => a
        case Left(e)  => throw IllegalArgumentException(e.format(input))

    /** Runs `p` from index 0 and returns `(value, remainingSuffix)`. */
    def runPrefix(input: String): Either[Failure, (A, String)] =
      p(input, 0).map((a, j) => a -> input.substring(j))

    def map[B](f: A => B): Parser[B] = (input, i) =>
      p(input, i).map((a, j) => f(a) -> j)

    def flatMap[B](f: A => Parser[B]): Parser[B] = (input, i) =>
      p(input, i).flatMap((a, j) => f(a)(input, j))

    def map2[B, C](other: => Parser[B])(f: (A, B) => C): Parser[C] =
      p.flatMap(a => other.map(b => f(a, b)))

    def zip[B](other: => Parser[B]): Parser[(A, B)] =
      p.map2(other)(_ -> _)

    def **[B](other: => Parser[B]): Parser[(A, B)] = p.zip(other)

    def *>[B](other: => Parser[B]): Parser[B] =
      p.flatMap(_ => other)

    def <*(other: => Parser[Any]): Parser[A] =
      p.flatMap(a => other.as(a))

    def between(open: Parser[Any], close: Parser[Any]): Parser[A] =
      open *> p <* close

    /** Consumes trailing horizontal `spaces` (never crosses `\n`). */
    def token: Parser[A] = p <* spaces

    /** Replaces the expected message when `p` fails without advancing past its
      * start; preserves deeper failures inside `p`.
      */
    def label(expected: String): Parser[A] = (input, i) =>
      p(input, i).left.map: e =>
        if e.offset > i then e else Failure.one(i, expected)

    /** Returns the raw substring of `input` consumed by `p`. */
    def slice: Parser[String] = (input, i) =>
      p(input, i).map((_, j) => input.substring(i, j) -> j)

    def as[B](b: => B): Parser[B] = p.map(_ => b)

    /** Tries `p`; on any failure, backtracks to the same offset and tries
      * `other`, keeping the furthest failure if both fail.
      */
    infix def or[A1 >: A](other: => Parser[A1]): Parser[A1] = (input, i) =>
      p(input, i) match
        case ok @ Right(_) => ok
        case Left(e1)      =>
          other(input, i) match
            case ok @ Right(_) => ok
            case Left(e2)      => Left(e1.merge(e2))

    def |[A1 >: A](other: => Parser[A1]): Parser[A1] = p.or(other)

    def opt: Parser[Option[A]] =
      p.map(Some(_)) | succeed(None)

    /** Zero or more repetitions; stops on failure or zero-width match. */
    def many: Parser[Vector[A]] = (input, start) =>
      val out = Vector.newBuilder[A]
      @tailrec
      def loop(i: Int): (Vector[A], Int) =
        p(input, i) match
          case Right((a, j)) if j > i =>
            out += a
            loop(j)
          case _ => out.result() -> i
      Right(loop(start))

    /** One or more repetitions. */
    def many1: Parser[Vector[A]] =
      p.map2(p.many)(_ +: _)

    /** Exactly `n` repetitions (`n >= 0`); throws `IllegalArgumentException` if
      * `n < 0`.
      */
    def listOfN(n: Int): Parser[Vector[A]] =
      require(n >= 0, s"n must be non-negative, got $n")
      (input, start) =>
        val out = Vector.newBuilder[A]
        @tailrec
        def loop(i: Int, rem: Int): Either[Failure, (Vector[A], Int)] =
          if rem == 0 then Right(out.result() -> i)
          else
            p(input, i) match
              case Right((a, j)) =>
                out += a
                loop(j, rem - 1)
              case Left(e) => Left(e)
        loop(start, n)

    /** One or more `p` separated by `separator`. */
    def sep1(separator: Parser[Any]): Parser[Vector[A]] =
      p.map2((separator *> p).many)(_ +: _)

    /** Zero or more `p` separated by `separator`. */
    def sep(separator: Parser[Any]): Parser[Vector[A]] =
      p.sep1(separator) | succeed(Vector.empty)

    /** Left-associative operator chain (`chainl1`): `((a op b) op c)`. */
    def foldLeft(op: Parser[(A, A) => A]): Parser[A] =
      p.zip((op ** p).many)
        .map: (a, fsa) =>
          fsa.foldLeft(a):
            case (acc, (f, rhs)) => f(acc, rhs)

end Parser

import scala.util.Try

/** An exact fraction `num / den`, always stored in lowest terms with a positive
  * denominator, so equal values are equal objects: `Rational(2, 4)` and
  * `Rational(1, 2)` are the same.
  */
final case class Rational private (num: BigInt, den: BigInt)
    extends Ordered[Rational]:
  def +(that: Rational): Rational =
    Rational(num * that.den + that.num * den, den * that.den)
  def -(that: Rational): Rational =
    Rational(num * that.den - that.num * den, den * that.den)
  def *(that: Rational): Rational = Rational(num * that.num, den * that.den)

  /** Throws `ArithmeticException` when `that` is 0. */
  def /(that: Rational): Rational = Rational(num * that.den, den * that.num)

  def unary_- : Rational = new Rational(-num, den)
  def abs: Rational = new Rational(num.abs, den)

  /** −1, 0, or 1, the sign of the fraction. */
  def signum: Int = num.signum
  def isZero: Boolean = num == 0
  def isWhole: Boolean = den == 1

  /** The value as a whole number, or `None` if it's a fraction. */
  def toWhole: Option[BigInt] = Option.when(isWhole)(num)
  def toDouble: Double = (BigDecimal(num) / BigDecimal(den)).toDouble

  def compare(that: Rational): Int = (num * that.den).compare(that.num * den)

  override def toString: String =
    if isWhole then num.toString else s"$num/$den"

object Rational:
  val zero: Rational = new Rational(0, 1)
  val one: Rational = new Rational(1, 1)

  /** Throws `ArithmeticException` when `den` is 0. */
  def apply(num: BigInt, den: BigInt = 1): Rational =
    if den == 0 then throw ArithmeticException(s"$num/0: denominator is zero")
    val g = num.gcd(den) * den.signum
    new Rational(num / g, den / g)

  /** Lets generic code use `+ − × ÷`, `sum`, `max`, and sorting. */
  given Fractional[Rational]:
    def plus(x: Rational, y: Rational) = x + y
    def minus(x: Rational, y: Rational) = x - y
    def times(x: Rational, y: Rational) = x * y
    def div(x: Rational, y: Rational) = x / y
    def negate(x: Rational) = -x
    def fromInt(x: Int) = Rational(x)
    def parseString(s: String) = s.split('/') match
      case Array(n)    => Try(Rational(BigInt(n))).toOption
      case Array(n, d) => Try(Rational(BigInt(n), BigInt(d))).toOption
      case _           => None
    def toInt(x: Rational) = (x.num / x.den).toInt
    def toLong(x: Rational) = (x.num / x.den).toLong
    def toFloat(x: Rational) = x.toDouble.toFloat
    def toDouble(x: Rational) = x.toDouble
    def compare(x: Rational, y: Rational) = x.compare(y)

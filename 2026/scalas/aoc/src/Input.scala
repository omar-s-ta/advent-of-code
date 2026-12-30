import scala.io.Source
import scala.util.Using

/** Puzzle input (`Real` or `Sample` classpath resource, or `Inline` test
  * string), read once on first access and cached as immutable values.
  */
enum Input:
  case Real(resourceName: String)
  case Sample(resourceName: String)
  case Inline(text: String)

  private def load: String =
    this match
      case Real(name)   => Using.resource(Source.fromResource(name))(_.mkString)
      case Sample(name) => Using.resource(Source.fromResource(name))(_.mkString)
      case Inline(text) => text

  /** Full text with `\r\n` normalised to `\n` and trailing `\n`s stripped
    * (trailing spaces on lines are preserved).
    */
  lazy val raw: String =
    val norm = load.replace("\r\n", "\n")
    norm.substring(0, norm.lastIndexWhere(_ != '\n') + 1)

  /** Every line in order (`Vector.empty` when empty). */
  lazy val lines: Vector[String] =
    if raw.isEmpty then Vector.empty else raw.linesIterator.toVector

  /** Non-empty lines in order. */
  lazy val nonEmptyLines: Vector[String] =
    lines.filterNot(_.isEmpty)

  /** Selects a parameter that differs between sample/inline and real specs. */
  def pick[A](sample: => A, real: => A): A =
    this match
      case Sample(_) | Inline(_) => sample
      case Real(_)               => real

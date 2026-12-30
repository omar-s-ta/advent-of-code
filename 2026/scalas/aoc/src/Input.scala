import scala.io.Source
import scala.util.Using

/** Classpath puzzle input (`Real` or `Sample`), read once on first access and
  * cached as immutable values.
  */
enum Input(resourceName: String):
  case Real(name: String) extends Input(name)
  case Sample(name: String) extends Input(name)

  /** Full file with `\r\n` normalised to `\n` and trailing `\n`s stripped
    * (trailing spaces on lines are preserved).
    */
  lazy val raw: String =
    val norm = Using
      .resource(Source.fromResource(resourceName))(_.mkString)
      .replace("\r\n", "\n")
    norm.substring(0, norm.lastIndexWhere(_ != '\n') + 1)

  /** Every line in order (`Vector.empty` when the file is empty). */
  lazy val lines: Vector[String] =
    if raw.isEmpty then Vector.empty else raw.linesIterator.toVector

  /** Non-empty lines in order. */
  lazy val nonEmptyLines: Vector[String] =
    lines.filterNot(_.isEmpty)

  /** Selects a parameter that differs between sample and real puzzle specs. */
  def pick[A](sample: => A, real: => A): A =
    this match
      case Sample(_) => sample
      case Real(_)   => real

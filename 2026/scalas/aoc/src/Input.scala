import scala.io.Source
import scala.util.Using

enum Input(resourceName: String):
  case Real(name: String) extends Input(name)
  case Sample(name: String) extends Input(name)

  lazy val raw: String =
    Using
      .resource(Source.fromResource(resourceName))(_.mkString)
      .replace("\r\n", "\n")
      .reverse
      .dropWhile(_ == '\n')
      .reverse

  lazy val lines: Vector[String] =
    if raw.isEmpty then Vector.empty else raw.linesIterator.toVector

  lazy val nonEmptyLines: Vector[String] =
    lines.filterNot(_.isEmpty)

  def pick[A](sample: => A, real: => A): A =
    this match
      case Sample(_) => sample
      case Real(_)   => real

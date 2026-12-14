import scala.io.Source
import scala.util.Using

enum Input(resourceName: String):
  case Real(name: String) extends Input(name)
  case Sample(name: String) extends Input(name)

  def asLine: String =
    Using.resource(Source.fromResource(resourceName))(
      _.mkString.stripTrailing()
    )

  def lines: Iterator[String] =
    asLine.linesIterator

  def nonEmptyLines: Iterator[String] =
    lines.filterNot(_.isEmpty)

  def pick[A](sample: => A, real: => A): A =
    this match
      case Sample(_) => sample
      case Real(_)   => real

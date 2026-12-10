import scala.io.Source
import scala.util.Using

final class Input(resourceName: String):
  def asLine: String =
    Using.resource(Source.fromResource(resourceName))(
      _.mkString.stripTrailing()
    )

  def lines: Iterator[String] =
    asLine.linesIterator

  def nonEmptyLines: Iterator[String] =
    lines.filterNot(_.isEmpty)

object Input:
  def apply(resourceName: String): Input =
    new Input(resourceName)

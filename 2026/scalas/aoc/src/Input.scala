import scala.io.Source
import scala.util.Using

object Input:
  def read(name: String): String =
    Using.resource(Source.fromResource(name))(_.mkString)

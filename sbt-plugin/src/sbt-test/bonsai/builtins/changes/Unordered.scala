package demo

import scala.util.Try
import java.nio.file.Path

object Unordered {
  def path(name: String): Try[Path] = Try(Path.of(name))
}

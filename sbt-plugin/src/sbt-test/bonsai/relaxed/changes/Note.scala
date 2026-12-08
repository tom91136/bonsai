package demo

object Note {
  def value: Option[Int] = scala.util.Try(Option(1)).getOrElse(None)
}

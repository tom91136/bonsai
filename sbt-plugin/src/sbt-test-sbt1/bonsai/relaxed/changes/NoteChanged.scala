package demo

object Note {
  def value: Option[Int] = scala.util.Try(Option(2)).getOrElse(None)
}

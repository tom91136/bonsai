package demo

object Local {
  def one(values: Map[String, Int]): Int = {
    val unused = values.get("a")
    1
  }
}

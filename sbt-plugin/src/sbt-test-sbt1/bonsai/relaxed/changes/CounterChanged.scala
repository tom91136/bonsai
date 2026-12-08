package demo

final class Counter {
  private var count = 10

  def next(): Int = {
    count += 3
    count
  }
}

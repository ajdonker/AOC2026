object Day5 {
  val functions: List[Int => Int] = List(
    x => x * 10 + 2,
    x => x * 10 + 5,
    x => x * 6,
    x => x * 7,
    x => x / 2,
    x => x.toString.replace('0','9').toInt,
    x => x.toString.replace('1','9').toInt,
    x => x.toOctalString.toInt,
    x => (x - x % 10) / 10
  )
  @scala.annotation.tailrec
  def explore(current: Set[Int], visited: Set[Int]): Set[Int] = {
    val next = current.flatMap(x => functions.map(f => f(x)))
      .filter(x => x >= 0 && x <= 9999)
      .diff(visited)
    if(next.isEmpty)
      visited
    else
      explore(next, visited ++ next)

  }
}
@main
def day5part1(): Unit = {
  val x = 0
  val outputs = Day5.functions.flatMap(f =>
    Day5.functions.flatMap( g =>
      Day5.functions.map(h => h(g(f(x))))
    )
  ).distinct
  val total = outputs.sum
  println(outputs)
  println(total)
}
@main
def day5part2(): Unit = {
  val x = 0
  val outputs = Day5.explore(Set(x),Set(x))
  val total = outputs.sum
  println(total)
}
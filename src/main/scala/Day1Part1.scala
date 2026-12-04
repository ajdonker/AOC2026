import scala.io.Source
@main
def day1(): Unit = {
  val lines = Source.fromFile("src/main/input/Day1Part1").getLines().toList
  val totalsByKey = lines.groupMapReduce(_.trim.toInt)(_ => 1)(_ + _)
  val result = totalsByKey.toSeq.sortBy((number, count) => count).take(3).map(_._1).product
  println(s"First 3 nums: $result")
}


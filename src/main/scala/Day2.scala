import Day2.{distRYOGBV, map}

import scala.io.Source
import scala.util.chaining.scalaUtilChainingOps
object Day2 {
  val map: Map[String, Int] = Map("r" -> 0, "o" -> 1, "y" -> 2, "g" -> 3, "b" -> 4, "v" -> 5)
  def distRYOGBV(a: String,b: String): Int =
    if(a == b) 6
    else
      (map(a) - map(b) + 6) % 6
}
@main
def day2part1(): Unit = {
  val line = Source.fromFile("src/main/input/Day2Part1").getLines().mkString.map(_.toString).toList
  // mod 6 roygbv
  // puzzle input is how it moves around ROYGBV
  val result = line.foldLeft((0,"r")){
    case((sum, prev), elem) =>
      val added = distRYOGBV(elem, prev)
        .tap(a => println(s"prev = $prev, curr = $elem, added = $a"))
      (sum + added, elem)
  }._1
  println(s"Result: $result")
}
@main
def day2part2(): Unit = {
  val line = Source.fromFile("src/main/input/Day2Part1").getLines().mkString.map(_.toString).toList
  // mod 6 roygbv
  val order = "rvbgyo"
  val totalsByLetter = line.groupMapReduce(x => x)(_ => 1)(_ + _).toList.sortBy{
    case (letter, freq) => order.indexOf(letter)
  }
  totalsByLetter.foreach((letter, freq) => println(s"$letter, $freq"))
  val result = totalsByLetter.foldLeft((0,"r")) {
    case((sum, prev), (elem, freq)) =>
      val added = ((freq - 1) * 6 + distRYOGBV(elem, prev))
        .tap(a => println(s"prev = $prev, curr = $elem, freq = $freq, added = $a"))
      (sum + added, elem)
  }._1
  println(s"Result: $result")

}

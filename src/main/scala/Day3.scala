import scala.io.Source
import scala.math.min
object Day3 {

}
@main
def day3part1(): Unit = {
  val grid = Source.fromFile("src/main/input/Day3").getLines().map(_.toArray).toArray
  val n = grid.length
  val m = grid(0).length

  val dp = grid.map(_.map(_ => 0))
  // largest side length square ending in i,j
  for (i <- 1 until n) {
    for (j <- 1 until m) {
      for (d <- 1 to min(i, j)) {
        if (grid(i)(j) == '#' &&
          grid(i - d)(j) == '#' &&
          grid(i - d)(j - d) == '#' &&
          grid(i)(j - d) == '#') {
          dp(i)(j) += 1
        }
      }
    }
  }
  dp.foreach(row => println(row.mkString(" ")))
  val answer = dp.flatten.sum
  print(s"Answer: $answer")
}

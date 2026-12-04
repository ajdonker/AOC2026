import scala.io.Source

object Day4 {
  val lines: Seq[String] = Source.fromFile("src/main/input/Day4").getLines().toList
  val singleString: String = lines.foldLeft("")(_ + _)
}
@main
def day4part1(): Unit = {
  val results = Day4.lines.map(line => {
    (1 to line.length).find(k => {
      val seen = scala.collection.mutable.Map[Int, Char]()

      line.indices.forall(i => {
        val c = line(i)
        val r = i % k

        if (c == '?') {
          true
        } else if (!seen.contains(r)) {
          seen(r) = c
          true
        } else {
          seen(r) == c
        }
      })
    }).get
  }).sum.toString
  print(s"Answer: $results")
}
@main
def day4part2(): Unit = {
  val input = Day4.singleString
  val result = (1 to input.length).find(k => {
    val seen = scala.collection.mutable.Map[Int, Char]()

    input.indices.forall(i => {
      val c = input(i)
      val r = i % k

      if (c == '?') {
        true
      } else if (!seen.contains(r)) {
        seen(r) = c
        true
      } else {
        seen(r) == c
      }
    })
  }).get
  print(s"Answer: $result")
}
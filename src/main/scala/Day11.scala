import Day11.input
import scala.io.Source

object Day11 {
  val input: List[String] = Source.fromFile("src/main/input/Day11").getLines().toList
}
@main
def day11part1(): Unit = {
  val instructions: List[Long => Long] = input.map { line =>
    val parts = line.split(" if ")

    val expr = parts(0).stripPrefix("acc = ").split(" ").toList
    val condition = parts.lift(1).map(_.split(" ").toList)

    val exec: Long => Long = expr match
      case List("acc", "+", n) => // acc + n
        acc => acc + n.toLong
      case List("acc", "-", n) => // acc - n
        acc => acc - n.toLong
      case List(n, "-", "acc") => // n - acc
        acc => n.toLong - acc

    condition match
      case None => exec
      case Some(List("acc","<",n)) =>
        acc => if acc < n.toLong then exec(acc) else acc
      case Some(List("acc",">",n)) =>
        acc => if acc > n.toLong then exec(acc) else acc
      case Some(_: List[String]) => exec

  }
  val result = instructions.foldLeft(2026L){
    (acc, instruction) => instruction(acc)
  }
  println(s"Result is $result")
}

@main
def day11part2(): Unit = {

  type Interval = (Long, Long)

  // Merge overlapping or adjacent intervals.
  def merge(intervals: List[Interval]): List[Interval] =
    intervals.sortBy(_._1).foldLeft(List.empty[Interval]) {
      case ((lo, hi) :: rest, (nextLo, nextHi))
        if nextLo <= hi || (hi != Long.MaxValue && nextLo == hi + 1) =>
        (lo, hi.max(nextHi)) :: rest

      case (acc, interval) =>
        interval :: acc
    }.reverse

  val instructions: List[List[Interval] => List[Interval]] =
    input.map { line =>
      val parts = line.split(" if ")

      val expr = parts(0).stripPrefix("acc = ").split(" ").toList
      val condition = parts.lift(1).map(_.split(" ").toList)

      // Inverse expression, applied to an interval.
      val inverse: Interval => Interval = expr match
        case List("acc", "+", n) =>
          (lo, hi) => (lo - n.toLong, hi - n.toLong)

        case List("acc", "-", n) =>
          (lo, hi) => (lo + n.toLong, hi + n.toLong)

        case List(n, "-", "acc") =>
          (lo, hi) => (n.toLong - hi, n.toLong - lo)

      // Apply inverse and account for conditional branches.
      val transform: Interval => List[Interval] = condition match

        case None =>
          interval => List(inverse(interval))

        case Some(List("acc", "<", n)) =>
          val threshold = n.toLong

          interval =>
            val (lo, hi) = interval
            val (invLo, invHi) = inverse(interval)

            val executed =
              (invLo, invHi.min(threshold - 1))

            val skipped =
              (lo.max(threshold), hi)

            List(executed, skipped)
              .filter((a, b) => a <= b)

        case Some(List("acc", ">", n)) =>
          val threshold = n.toLong

          interval =>
            val (lo, hi) = interval
            val (invLo, invHi) = inverse(interval)

            val executed =
              (invLo.max(threshold + 1), invHi)

            val skipped =
              (lo, hi.min(threshold))

            List(executed, skipped)
              .filter((a, b) => a <= b)

        case Some(_: List[String]) =>
          interval => List(inverse(interval))

      // Transform a collection of intervals.
      val transformAll: List[Interval] => List[Interval] =
        (intervals: List[Interval]) =>
          merge(intervals.flatMap(transform))
      transformAll
    }.toList

  val possibleInputs = instructions.reverse.foldLeft(List((2026L, 2026L))) {
    (intervals, inverse) =>
      inverse(intervals)
  }

  println(s"Number of intervals: ${possibleInputs.size}")

  val intSolutions = possibleInputs.map { case (lo, hi) =>
    (lo.max(Int.MinValue.toLong), hi.min(Int.MaxValue.toLong))
  }.filter { case (lo, hi) => lo <= hi }

  val count = intSolutions.map { case (lo, hi) =>
    hi - lo + 1
  }.sum

  println(s"Number of possible Int inputs: $count")
}

//> using scala 3.10.1

package day01

def part1(input: String): Int =
  given Ordering[Int] = Ordering.Int.reverse // biggest first
  find(input)

def part2(input: String): Int =
  given Ordering[Int] = Ordering.Int // smallest first
  find(input)

def find(input: String)(using Ordering[Int]): Int =
  val ints = input.linesIterator.map(_.toInt).to(IArray)
  val counts = ints.groupBy(identity)
  val top3 = counts.to(IArray).sortBy(_(1).size).take(3).map(_(0))
  top3.product

@main def run() =
  val input = scala.util.Using(scala.io.Source.fromFile("inputs/2026_day01.txt"))(_.mkString).get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)
//> using scala 3.10.1

package day05

import scala.util.boundary, boundary.{break, Label}
import scala.collection.mutable.BitSet

inline def loop(inline f: Label[Unit] ?=> Unit): Unit =
  boundary:
    while true do
      f

def press(acc: String, btn: String) = btn match
  case s"*$a"    => "" + (acc.toInt * a.toInt)
  case s"/$a"    => "" + (acc.toInt / a.toInt)
  case s"$a->$b" => acc.replaceAllLiterally(a, b)
  case "oct"     => java.lang.Integer.toOctalString(acc.toInt)
  case "bksp"    =>
    val d = acc.dropRight(1)
    if d.isEmpty() then "0" else d
  case a         => if acc == "0" then a else acc ++ a

def guardedPress(acc: String, btn: String): String =
  val res = press(acc, btn)
  if res.size > 4 then
    acc
  else
    res

def part1(input: String): Int =
  val instructions = input.split(" ").map(_.drop(1).dropRight(1))
  val permutations =
    for
      a <- instructions
      b <- instructions
      c <- instructions
    yield List(a, b, c)
  val a = permutations.distinct
    .map: grp =>
        grp
          .foldLeft("0")(press)
          .toInt
    .distinct
    .sum
  a

def part2(input: String): Int =
  val instructions = input.split(" ").map(_.drop(1).dropRight(1))
  val seen = BitSet.empty
  seen += 0
  var backlog = List.empty[String]
  var explore = List("0") // valid displays "seen for first time"
  loop:
    // for each new display, try each button, all presses that yield an unseen value get added
    // to explore again else continue.
    // if there are nothing left to explore then exit.
    for
      h <- explore
      b <- instructions
    do
      val (d, i) =
        val d = guardedPress(h, b)
        d -> d.toInt
      assert(i >= 0, s"saw negative $i")
      if seen.add(i) then
        backlog ::= d
    if backlog.isEmpty then
      break()
    else
      explore = backlog
      backlog = Nil
  seen.sum

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day05.txt"))(
      _.mkString
    )
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

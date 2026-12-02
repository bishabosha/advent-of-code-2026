//> using scala 3.10.1

package day02

import scala.util.boundary, boundary.{break, Label}

inline def loop(arr: IArray[Int])(inline f: Int => Unit): Unit =
  var i = 0
  while i < arr.length do
    f(arr(i))
    i += 1

inline def unfold[S](initial: S)(inline f: Label[S] ?=> S => S): S =
  var state = initial
  boundary:
    while true do state = f(state)
    ???

val sequence = "roygbv"
val size = sequence.size
val indices = sequence.zipWithIndex.toMap

def solve(input: String)[S](z: IArray[Int] => S)(
    next: (S, Int, Int) => (S, Int)
): Int =
  val program = input.map(indices).to(IArray)
  var dist = 0
  var pos = 0
  var state = z(program)
  loop(program): symbol =>
    val (state1, pos1) = next(state, pos, symbol)
    val travelled =
      if pos1 > pos then pos1 - pos
      else size + pos1 - pos
    dist += travelled
    pos = pos1
    state = state1
  dist

def part1(input: String): Int =
  solve(input)(_ => ())((_, _, x) => ((), x))

def part2(input: String): Int =
  def frequencies(program: IArray[Int]) =
    program.groupBy(identity).mapValues(_.size).toMap

  solve(input)(frequencies)((freqs, pos, _) =>
    unfold((freqs, pos)): (freqs, candidate) =>
      freqs.get(candidate) match
        case Some(count) =>
          val freqs1 =
            if count == 1 then freqs - candidate
            else freqs + (candidate -> (count - 1))
          break(freqs1 -> candidate)
        case None =>
          freqs -> (candidate - 1 + size) % size
  )

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day02.txt"))(_.mkString)
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

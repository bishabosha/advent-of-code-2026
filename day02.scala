//> using scala 3.10.1

package day02

import scala.util.boundary, boundary.{break, Label}

inline def loopState[S](initial: S)[R](inline f: Label[R] ?=> S => S): R =
  var state = initial
  boundary:
    while true do state = f(state)
    ???

val sequence = "roygbv"
val size = sequence.size
val indices = sequence.zipWithIndex.toMap

def distance(pos: Int, pos1: Int) =
  if pos1 > pos then pos1 - pos
  else size + pos1 - pos

def mkProgram(input: String) = input.map(indices).to(IArray)

def part1(input: String): Int =
  val program = mkProgram(input)
  loopState((0, 0, 0)): (i, pos, dist) =>
    if i == program.length then break(dist)
    else
      val pos1 = program(i)
      (i + 1, pos1, dist + distance(pos, pos1))

def part2(input: String): Int =
  def next(pos: Int) = (pos - 1 + size) % size
  val frequencies =
    mkProgram(input).groupBy(identity).mapValues(_.size).toMap
  loopState((frequencies, 0, 0, 0)): (freqs, pos, candidate, dist) =>
    if freqs.isEmpty then break(dist)
    else
      freqs.get(candidate) match
        case Some(count) =>
          (
            freqs - candidate,
            candidate,
            next(candidate),
            dist + (distance(pos, candidate) + (count - 1) * size)
          )
        case None =>
          (freqs, pos, next(candidate), dist)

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

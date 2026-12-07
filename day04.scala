//> using scala 3.10.1

package day04

import scala.util.boundary, boundary.{break, Label}

inline def loop[R](inline f: Label[R] ?=> Unit): R =
  boundary:
    while true do f
    ???

def part1(input: String): Int =
  input.linesIterator
    .map: explore =>
      var candidate = 1
      var subs = Map.empty[Int, Char]
      loop:
        def unify(li: Int, ci: Int): Boolean =
          val l = explore(li)
          val c = explore(ci)
          if l == c then true
          else if l == '?' then
            subs.get(li) match
              case Some(sub: Char) => c == sub || c == '?'
              case None            =>
                if c != '?' then subs += (li -> c)
                true
          else c == '?'
        var li = 0
        var ci = candidate
        val valid = loop:
          if ci == explore.size then break(true)
          if !unify(li, ci) then break(false)
          else
            li = (li + 1) % candidate
            ci += 1
        if valid then break(candidate)
        else
          candidate += 1
          subs = Map.empty
    .sum

def part2(input: String): Int =
  part1(input.linesIterator.mkString)

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day04.txt"))(
      _.mkString
    )
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

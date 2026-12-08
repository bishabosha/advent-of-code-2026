//> using scala 3.10.1
//> using dep io.github.bishabosha::enhanced-string-interpolator::1.0.2

package day07

import scala.util.boundary, boundary.{break, Label}
import stringmatching.regex.Interpolators.r
import scala.collection.immutable.Queue
import scala.collection.mutable.BitSet

inline def loop[R](inline f: Label[R] ?=> Unit): R =
  boundary:
    while true do f
    ???

enum Code:
  case At(v: String, y: Int, x: Int)
  case Delta(v: String, y: Int, x: Int, from: String)
  case Between(v: String, from: String, to: String)

object Diff:
  def unapply(nd: String): Option[Int] = nd match
    case r"-$n%d" => Some(-n)
    case r"+$n%d" => Some(n)
    case _        => None

def parse(input: String): Vector[Code] =
  input.linesIterator
    .map:
      case r"$v is at $y%d,$x%d"          => Code.At(v, y, x)
      case r"$v is between $from and $to" => Code.Between(v, from, to)
      case r"$v is ${Diff(y)},${Diff(x)} from $from" =>
        Code.Delta(v, y, x, from)
    .toVector

def part1(input: String): String =
  val instructions = parse(input)
  instructions.foreach(println)
  var state = Map.empty[String, (y: Int, x: Int)]
  var backlog = List.empty[Code]
  var explore = instructions.toList
  loop:
    for e <- explore do
      e match
        case Code.At(v, y, x) =>
          state = state.updatedWith(v):
            case Some(err) => sys.error(s"$v At(...) was already set? to $err")
            case None      => Some(y -> x)
        case Code.Delta(v, y, x, from) =>
          state.get(from) match
            case Some(coord) =>
              state = state.updatedWith(v):
                case Some(err) =>
                  sys.error(s"$v Delta(...) was already set? to $err")
                case None => Some((coord.y + y) -> (coord.x + x))
            case None =>
              backlog ::= e

        case Code.Between(v, from, to) =>
          state.get(from).zip(state.get(to)) match
            case Some((from0, to0)) =>
              state = state.updatedWith(v):
                case Some(err) =>
                  sys.error(s"$v Between(...) was already set? to $err")
                case None =>
                  Some((from0.y + to0.y) / 2 -> (from0.x + to0.x) / 2)
            case None =>
              backlog ::= e

    state.get("SHOVEL") match
      case Some(shovel) => break(s"${shovel.y},${shovel.x}")
      case None         =>
        if backlog.nonEmpty then
          // println(s"loop again, backlog = ${backlog.size}; seen = $state")
          explore = backlog
          backlog = Nil
        else break("ERROR! not found, and nothing left")

def part2(input: String): String =
  // all code below is garbage - you cannot solve by just plugging holes in a loop, this is
  // basically simultaneous equations that have multiple interlocking dependencies,
  // that need to be solved together
  ???
  // val instructions = parse(input)
  // val lookup = instructions
  //   .map: b =>
  //     b match
  //       case Code.At(v, _, _)       => v -> b
  //       case Code.Delta(v, _, _, _) => v -> b
  //       case Code.Between(v, _, _)  => v -> b
  //   .toMap
  // val byMention = instructions
  //   .flatMap: b =>
  //     b match
  //       case Code.At(v, y, x)          => Seq(v -> v)
  //       case Code.Delta(v, y, x, from) => Seq(from -> v, v -> v)
  //       case Code.Between(v, from, to) => Seq(from -> v, to -> v, v -> v)
  //   .groupMap((k, _) => k)((_, c) => c)
  //   .view
  //   .mapValues(_.distinct)
  //   .toMap
  //   .withDefaultValue(Vector.empty)
  // val edgesOut = instructions
  //   .flatMap: b =>
  //     b match
  //       case Code.At(v, y, x)          => Seq()
  //       case Code.Delta(v, y, x, from) => Seq(v -> from)
  //       case Code.Between(v, from, to) => Seq(v -> from, v -> to)
  //   .groupMap((k, _) => k)((_, c) => c)
  //   .view
  //   .mapValues(_.distinct)
  //   .toMap
  //   .withDefaultValue(Vector.empty)
  // // val edgesOut =
  // //   Map.empty[String, Vector[String]].withDefaultValue(Vector.empty)

  // instructions.foreach(println)
  // var state = Map.empty[String, (y: Int, x: Int)]
  // var backlog = Set.empty[String]
  // var explore = Set.empty[String]
  // var seen = Set.empty[String]

  // def find(target: String): Either[String, String] =
  //   explore = Set(target)
  //   loop:
  //     var stateOld = state
  //     for e <- explore do
  //       lookup.get(e) match
  //         case None =>
  //           // ???
  //           for c <- byMention(e) do
  //             lookup(c) match
  //               case Code.Delta(v, y, x, from) =>
  //                 if from == e then
  //                   state.get(v) match
  //                     case Some(reverseCoord) =>
  //                       state = state.updatedWith(from):
  //                         case before @ Some(err) => before
  //                         // sys.error(s"$e Delta(...) was already set? to $err")
  //                         case None =>
  //                           seen += from
  //                           Some((y - reverseCoord.y) -> (x - reverseCoord.x))
  //                     case None =>
  //                       () // ignore
  //                 else () // ignore
  //               case Code.Between(v, from, to) =>
  //                 () // ignore
  //               case Code.At(v, y, x) =>
  //                 () // ignore

  //         case Some(code) =>
  //           code match
  //             case Code.At(v, y, x) =>
  //               state = state.updatedWith(v):
  //                 case before @ Some(err) => before
  //                 // sys.error(s"$e At(...) was already set? to $err")
  //                 case None =>
  //                   seen += v
  //                   Some(y -> x)

  //             case Code.Delta(v, y, x, from) =>
  //               // if e == "JJGW" || e == "WGG" then
  //               //   println(
  //               //     s"$e with from at ${state.get(from)}, self at ${state.get(e)}, add next from $from: ${byMention(from)}"
  //               //   )
  //               state.get(from) match
  //                 case Some(coord) =>
  //                   state = state.updatedWith(v):
  //                     case before @ Some(err) => before
  //                     // sys.error(s"$e Delta(...) was already set? to $err")
  //                     case None =>
  //                       seen += v
  //                       Some((coord.y + y) -> (coord.x + x))
  //                 case None =>
  //                   // state.get(e) match
  //                   //   case Some(reverseCoord) =>
  //                   //     state = state.updatedWith(from):
  //                   //       case before @ Some(err) => before
  //                   //       // sys.error(s"$e Delta(...) was already set? to $err")
  //                   //       case None =>
  //                   //         Some((y - reverseCoord.y) -> (x - reverseCoord.x))
  //                   //   case None =>
  //                   backlog = (edgesOut(e) ++: byMention(e))
  //                     ++: (edgesOut(from) ++: byMention(from))
  //                     ++: backlog

  //             case Code.Between(v, from, to) =>
  //               (state.get(from), state.get(to)) match
  //                 case (Some(from0), Some(to0)) =>
  //                   state = state.updatedWith(v):
  //                     case before @ Some(err) => before
  //                     // sys.error(s"$e Between(...) was already set? to $err")
  //                     case None =>
  //                       seen += v
  //                       Some((from0.y + to0.y) / 2 -> (from0.x + to0.x) / 2)
  //                 case (None, Some(_)) =>
  //                   backlog = (edgesOut(e) ++: byMention(e))
  //                     ++: (edgesOut(from) ++: byMention(from))
  //                     ++: (edgesOut(to) ++: byMention(to))
  //                     ++: backlog
  //                 case (Some(_), None) =>
  //                   backlog = (edgesOut(e) ++: byMention(e))
  //                     ++: (edgesOut(from) ++: byMention(from))
  //                     ++: (edgesOut(to) ++: byMention(to))
  //                     ++: backlog
  //                 case (None, None) =>
  //                   backlog = (edgesOut(e) ++: byMention(e))
  //                     ++: (edgesOut(from) ++: byMention(from))
  //                     ++: (edgesOut(to) ++: byMention(to))
  //                     ++: backlog
  //     end for
  //     state.get(target) match
  //       case Some(coord) => break(Right(s"${coord.y},${coord.x}"))
  //       case None        =>
  //         if backlog.nonEmpty then
  //           val backlog0 = backlog.filterNot(seen)
  //           if backlog0 == explore && (stateOld eq state) then
  //             break(Left("FIXPOINT"))
  //           explore = backlog0
  //           backlog = Set()
  //           stateOld = state
  //         else break(Left(s"$target: ERROR! not found, and nothing left"))
  // end find

  // val shovelCoords = find("SHOVEL")

  // println(s"part 2: shovel @ $shovelCoords")

  // val Xcoords = find("X")

  // Xcoords match
  //   case Left(msg) =>
  //     println(
  //       s"X [$msg]: backlog = ${explore}; seen = ${state.size}"
  //     )
  //     // println(s"cant progress with backlog: " + backlog)
  //     // println("----")
  //     // println(s"state: " + state)
  //     println("state not considered? " + explore.exists(state.contains(_)))
  //     msg
  //   case Right(value) =>
  //     value

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day07.txt"))(
      _.mkString
    )
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

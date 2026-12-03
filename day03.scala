//> using scala 3.10.1

package day03

import scala.util.boundary, boundary.{break, Label}

def travel(from: (y: Int, x: Int), dir: (y: Int, x: Int), dist: Int) =
  (y = from.y + dir.y * dist, x = from.x + dir.x * dist)

class Grid(input: String):
  val grid = input.linesIterator.map(_.map(_ == '#').to(IArray)).to(IArray)
  val maxX = grid.indices.last
  val maxY = grid(0).indices.last
  def isTree(pos: (y: Int, x: Int)) =
    val (y, x) = pos
    y > 0 && y <= maxY && x > 0 && x <= maxX && grid(y)(x)

def part1(input: String): Int =
  // brute force
  val dirs = IArray(
    (y = 0, x = 1),
    (y = 1, x = 1),
    (y = 1, x = 0)
  )
  val g = Grid(input)
  (for
    (rowY, y) <- g.grid.zipWithIndex
    (isCorner, x) <- rowY.zipWithIndex
    if isCorner
  yield
    val corner = (y -> x)
    (1 to (g.maxX max g.maxY)).count(radius =>
      dirs.forall(dir => g.isTree(travel(corner, dir, radius)))
    )
  ).sum

def part2(input: String): Int =
  val g = Grid(input)
  type Pos = (y: Int, x: Int)
  val corners: IArray[(y: Int, x: Int)] =
    for
      (rowY, y) <- g.grid.zipWithIndex
      (isCorner, x) <- rowY.zipWithIndex
      if isCorner
    yield (y -> x)

  def dirs(origin: Pos, edge: Pos): Seq[Seq[(Pos, Pos)]] =
    val dy = edge.y - origin.y // tl -> tr
    val dx = edge.x - origin.x // tl -> tr
    val rotated = dx -> -dy // bottom left/br
    Seq(
      Seq(
        origin -> travel(origin, rotated, 1),
        edge -> travel(edge, rotated, 1)
      ),
      Seq(
        origin -> travel(origin, rotated, -1),
        edge -> travel(edge, rotated, -1)
      )
    )

  var trees = 0
  var edges = Map.empty[Pos, Set[Pos]]
  def seenEdge(t: Pos, u: Pos) =
    edges.get(t).exists(_.contains(u)) || edges.get(u).exists(_.contains(t))
  val allCorners = corners.toSet
  for c <- allCorners do
    var fromC = Set.empty[Pos]
    val remaining = allCorners - c
    for e <- remaining do
      var fromC1 = fromC
      var anyTree = false
      if !fromC1.contains(e) then
        fromC1 += e
        val search = dirs(c, e)
        for ts <- search
        do
          var isTree = true
          var fromC2 = fromC1
          for (t, u) <- ts if isTree do
            if remaining(u) && !seenEdge(t, u) && !fromC2(u) then fromC2 += u
            else isTree = false
          if isTree then
            anyTree = true
            trees += 1
            fromC1 = fromC2
      end if
      if anyTree then fromC = fromC1
    end for
    edges += (c -> fromC)
  trees

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day03.txt"))(
      _.mkString
    )
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

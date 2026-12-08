//> using scala 3.10.1
//> using dep io.github.bishabosha::enhanced-string-interpolator::1.0.2

package day06

import scala.util.boundary, boundary.{break, Label}
import stringmatching.regex.Interpolators.r
import scala.collection.immutable.Queue
import scala.collection.mutable.BitSet

inline def loop[R](inline f: Label[R] ?=> Unit): R =
  boundary:
    while true do f
    ???

type Grid = (matrix: Map[Int, Set[Int]], corners: IndexedSeq[Int])

def parse(input: String): Grid =
  val matrix = input.linesIterator.foldLeft(Map.empty[Int, Set[Int]]):
    (acc, l) =>
      l match
        case r"$i%d-${r"$js%d"}...(,)" =>
          val withJs = js.foldLeft(acc): (acc, j) =>
            acc.updatedWith(j):
              case Some(is) => Some(is + i)
              case None     => Some(Set(i))
          withJs.updatedWith(i):
            case Some(cons) => Some(cons ++ js + i)
            case None       => Some(js.toSet + i)
  val corners = matrix.filter((i, vs) => (vs - i).sizeIs == 2)
  assert(corners.size == 4)
  matrix -> corners.keySet.toVector

def distances(
    matrix: Map[Int, Set[Int]],
    inputs: IndexedSeq[Int]
): (perf: Map[Int, Int], dists: Map[Int, Vector[Int]]) =
  var perf = inputs.zipWithIndex.toMap
  val count = inputs.size
  val distances = scala.collection.mutable.HashMap.empty[Int, Array[Int]]
  inputs.foreach: input =>
    val idx = perf(input)
    def setDist(vertex: Int, dist: Int) =
      val arr = distances.getOrElseUpdate(vertex, Array.fill(count)(-1))
      arr(idx) = dist
    var seen = BitSet.empty + input
    setDist(input, 0)
    var explore = matrix(input).filterNot(seen).map(j => 1 -> j).toList
    var backlog = List.empty[(Int, Int)]
    loop:
      explore.foreach: (dist, j) =>
        setDist(j, dist)
        matrix(j)
          .filterNot(seen)
          .foreach: k =>
            if seen.add(k) then backlog ::= (dist + 1, k)
      if backlog.nonEmpty then
        explore = backlog.reverse
        backlog = Nil
      else break()
  perf -> distances.view.mapValues(_.toVector).toMap

def part1(input: String): Int =
  val grid = parse(input)
  distances(grid.matrix, grid.corners).dists
    .collectFirst({ case (k, ds) if ds.toSet.sizeIs == 1 => k })
    .get

def part2(input: String): String =
  val grid = parse(input)
  // corners are connected with lines.
  // we can identify tl,tr,bl as they have same distance
  // identify vertices on all edge lines.
  // intersection of 1's vertex with lines vertices give those points coords

  val lines = grid.matrix.filter((i, vs) => (vs - i).sizeIs == 3).keySet
  val cornerDists = distances(grid.matrix, grid.corners)
  val tl = cornerDists.perf.collectFirst({ case (k, 0) => k }).get
  println(cornerDists.perf)
  println(cornerDists.dists(tl))
  val (bl, tr, br) =
    val indices =
      cornerDists.dists(tl).zipWithIndex.sortBy(_(0)).drop(1).map(_(1))
    val List(bl, tr, br) =
      cornerDists.perf
        .filter(kv => indices.contains(kv(1)))
        .map(_(0))
        .toList
        .runtimeChecked
    (bl, tr, br)
  println(s"bl = $bl, tr = $tr, br = $br")

  val List(tl_bl0, tl_tr0) =
    (grid.matrix(tl).intersect(lines) - tl).toList.runtimeChecked
  val List(br_tr0, br_bl0) =
    (grid.matrix(br).intersect(lines) - bl).toList.runtimeChecked

  def makeLine(corner: Int, init: Int, ends: Set[Int]): Vector[Int] =
    val b = Vector.newBuilder[Int]
    b += corner += init
    var p = corner
    var c = init
    loop:
      (grid.matrix(c).intersect(lines) - c - p).toList match
        case head :: Nil =>
          b += head
          p = c
          c = head
        case Nil =>
          grid.matrix(c).intersect(ends).headOption match
            case Some(corner1) => break((b += corner1).result())
            case None          =>
              sys.error(
                s"did not link to a corner from $p,$c, curr = $b of size ${b.knownSize}; cons = ${grid.matrix(c)}"
              )
        case other =>
          sys.error(
            s"unexpected double link from $p,$c $other, curr = $b"
          )

  val tl_tr_m = makeLine(corner = tl, init = tl_tr0, ends = Set(bl, tr))
  val tl_bl_m = makeLine(corner = tl, init = tl_bl0, ends = Set(bl, tr))

  val tl_bl = Seq(tl_tr_m, tl_bl_m).find(_.last == bl).get
  val tl_tr = Seq(tl_tr_m, tl_bl_m).find(_.last == tr).get

  val bl_br = makeLine(
    corner = bl,
    init = (grid.matrix(bl).intersect(lines) -- tl_bl).head,
    ends = Set(br)
  )
  val tr_br = makeLine(
    corner = tr,
    init = (grid.matrix(tr).intersect(lines) -- tl_tr).head,
    ends = Set(br)
  )

  val distsTop = distances(grid.matrix, tl_tr).dists
  val distsLeft = distances(grid.matrix, tl_bl).dists
  val distsRight = distances(grid.matrix, tr_br).dists
  val distsBottom = distances(grid.matrix, bl_br).dists

  val real1 = (y = 47, x = 30)
  val real2 = (y = 29, x = 59)
  val real3 = (y = 56, x = 35)
  val dreal31 = (y = real3.y - real1.y, x = real3.x - real1.x)
  val dreal21 = (y = real2.y - real1.y, x = real2.x - real1.x)

  val allLines = Seq(distsTop, distsBottom, distsRight, distsLeft)

  val candidates = for
    y <- allLines
    x <- allLines
    if y `ne` x
    _1 = (y = y(1).min, x = x(1).min)
    _2 = (y = y(2).min, x = x(2).min)
    _3 = (y = y(3).min, x = x(3).min)
    d2_1 = (y = _2.y - _1.y, x = _2.x - _1.x)
    d3_1 = (y = _3.y - _1.y, x = _3.x - _1.x)
    if d3_1 == dreal31 && d2_1 == dreal21
  yield
    val dreal = (y = real1.y - _1.y, x = real1.x - _1.x)
    (y = y(2026).min + dreal.y, x = x(2026).min + dreal.x)

  val intoReal2026 = candidates.head
  "" + intoReal2026.y + "," + intoReal2026.x

@main def run() =
  val input = scala.util
    .Using(scala.io.Source.fromFile("inputs/2026_day06.txt"))(
      _.mkString
    )
    .get
  val p1 = part1(input)
  print("Part 1: ")
  println(p1)
  val p2 = part2(input)
  print("Part 2: ")
  println(p2)

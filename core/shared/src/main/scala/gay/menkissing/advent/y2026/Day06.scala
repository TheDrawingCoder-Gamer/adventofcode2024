package gay.menkissing.advent
package y2026

import scala.collection.mutable
import gay.menkissing.common.Debuginator
import gay.menkissing.common.Vec2
import gay.menkissing.common.{Grid, rem}
import gay.menkissing.common.algebras.given

object Day06 extends ProblemAdv:

  type Input = List[(Int, List[Int])]
  type OutputP1 = Int
  type OutputP2 = Vec2[Int]

  val debugger = Debuginator(active = false)
  def input = FileIO.getInput(2026, 6, test = true)

  extension (self: Vec2[Int])
    // specific to our coord system
    def rotate(by: Int): Vec2[Int] =
      by rem 4 match
        case 0 => self
        case 1 => Vec2(-self.y, self.x)
        case 2 => Vec2(-self.x, -self.y)
        case 3 => Vec2(self.y, -self.x)
    def rotateAbout(about: Vec2[Int], by: Int): Vec2[Int] =
      val t = self - about
      t.rotate(by) + about
  def parse(str: String): Input =
    str.trim.linesIterator.map:
      case s"$x-$y" => (x.toInt, y.split(",").map(_.toInt).toList)
    .toList

  // This feels too much unlike parsing so Im moving it out of parsing even if
  // i end up using it for both parts
  def toGraph(i: Input): Map[Int, Set[Int]] =
    i.foldLeft(Map.empty[Int, Set[Int]]): (cur, entry) =>
      entry._2.foldLeft(cur):
        case (cur, i) =>
          cur.updatedWith(i):
            case Some(v) => Some(v + entry._1)
            case None    => Some(Set(entry._1))
      .updatedWith(entry._1):
        case Some(v) => Some(v ++ entry._2)
        case None    => Some(entry._2.toSet)

  def getGrid(input: Input): Grid[Int] =
    val graph = toGraph(input)
    // ORTHOGONAL CONNECTIONS = GRID BASED JIGSAW PUZZLE
    val connectionCount = graph.mapValues(_.size)

    val sideLength = math.sqrt(graph.size).toInt
    val edges = connectionCount.filter(_._2 == 3)
    val corners = connectionCount.filter(_._2 == 2)
    val center = connectionCount.filter(_._2 == 4)
    debugger
      .assertEq(connectionCount.size, center.size + edges.size + corners.size)
    debugger.assertEq(4, corners.size)
    // Pick a corner to start from
    // I THINK rotation doesn't really matter?
    val mutArr = mutable.ArrayBuffer.fill(sideLength, sideLength)(-1)

    // We return the set so we don't end up stack overflowing
    val firstCorner = corners.head._1
    val p0_1 :: p1_0 :: Nil = graph(firstCorner).toList.runtimeChecked
    val alreadyPlaced = mutable.Set(firstCorner, p0_1, p1_0)
    mutArr(0)(0) = firstCorner
    mutArr(1)(0) = p0_1
    mutArr(0)(1) = p1_0
    def place(x: Int, y: Int)(id: Int): Unit =
      mutArr(y)(x) = id
      alreadyPlaced += id
    for
      y <- 0 until sideLength
      x <- 0 until sideLength
      // skip first
      if x != 0 || y != 0
      // bottom row will be filled by the time we get to it
      if y != sideLength - 1
    do
      // ???
      // we only need to place the two pieces below and to the right
      val id = mutArr(y)(x)
      val neighbors = graph(id).filterNot(alreadyPlaced.apply)

      // We need to actually fill in this row as we go
      val (constraint, onBelow) =
        if y == 0 || x == sideLength - 1
        then (mutArr(y + 1)(x - 1), true)
        else (mutArr(y - 1)(x + 1), false)

      val cnb = graph(constraint)
      val validBelow = if onBelow then neighbors & cnb else neighbors -- cnb
      val validRight = if onBelow then neighbors -- cnb else neighbors & cnb
      // validBelow will _always_ have entries, since we never do the bottom row
      debugger.assert(validBelow.size == 1)
      place(x, y + 1)(validBelow.head)
      if y == 0 && x != sideLength - 1 then
        // If this is the first row & not the last entry then validRight will _always_ have entries
        debugger.assert(validRight.size == 1)
        place(x + 1, y)(validRight.head)

    Grid(mutArr)

  def part1(input: Input): Int =
    val grid = getGrid(input)
    val center = grid.width / 2
    grid(center, center)
  def part2(input: Input): Vec2[Int] =
    val grid = getGrid(input)
    val (c1, c2, c3, target) =
      if grid.width == 3 then (Vec2(11, 20), Vec2(10, 22), Vec2(12, 20), 7)
      else (Vec2(47, 30), Vec2(29, 59), Vec2(56, 35), 2026)
    val p1 = grid.indexWhere(_ == 1).get
    val p2 = grid.indexWhere(_ == 2).get
    val p3 = grid.indexWhere(_ == 3).get
    val pT = grid.indexWhere(_ == target).get
    val op2 = p2 - p1
    val oc2 = c2 - c1
    val op3 = p3 - p1
    val oc3 = c3 - c1
    val correctRotation = (0 until 4)
      .find(r => op2.rotate(r) == oc2 && op3.rotate(r) == oc3).get

    (pT - p1).rotate(correctRotation) + c1

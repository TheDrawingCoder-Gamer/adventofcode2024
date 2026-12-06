package gay.menkissing.advent
package y2026

import scala.collection.mutable
import gay.menkissing.common.Debuginator
import gay.menkissing.common.Vec2
import gay.menkissing.common.Grid
import gay.menkissing.common.algebras.given
import cats.syntax.all.*

object Day06 extends ProblemAdv:

  type Input = List[(Int, List[Int])]
  type OutputP1 = Int
  type OutputP2 = String

  val debugger = Debuginator(active = true)
  def input = FileIO.getInput(2026, 6)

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
    do
      // ???
      // we only need to place the two pieces below and to the right
      val id = mutArr(y)(x)
      val neighbors = graph(id).filterNot(alreadyPlaced.apply)

      var validBelow = neighbors
      var validRight = neighbors
      if x == 0 then
        // assert(y != 0)
        val constraintTop = mutArr(y - 1)(x + 1)
        val cnb = graph(constraintTop)
        validRight = validRight & cnb
        validBelow = validBelow -- cnb
        // debugger.assert(validRight.size == 1)
        // place(x + 1, y)(validRight.head)
        if y != (sideLength - 1) then
          debugger.assert(validBelow.size == 1)
          place(x, y + 1)(validBelow.head)
      else if y != (sideLength - 1) then
        debugger.assert(neighbors.size <= 2)
        val constraintLeft = mutArr(y + 1)(x - 1)
        // consensual non binary
        val cnb = graph(constraintLeft)
        validBelow = validBelow & cnb
        validRight = validRight -- cnb
        debugger.assert(validBelow.size == 1)
        place(x, y + 1)(validBelow.head)
        if x != (sideLength - 1) && validRight.nonEmpty then
          debugger.assert(validRight.size == 1)
          place(x + 1, y)(validRight.head)
      else debugger.assert(neighbors.size == 0)

    Grid(mutArr)

  def part1(input: Input): Int =
    val grid = getGrid(input)
    val center = grid.width / 2
    grid(center, center)
  def part2(input: Input): String =
    val grid = getGrid(input)
    val p1 = grid.indexWhere(_ == 1).get
    val p2 = grid.indexWhere(_ == 2).get
    val p3 = grid.indexWhere(_ == 3).get
    val pT = grid.indexWhere(_ == 2026).get
    // did this via desmos LOL
    ???

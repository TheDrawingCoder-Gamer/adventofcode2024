package gay.menkissing.advent
package y2026

import gay.menkissing.common.Grid
import cats.syntax.all.*
import gay.menkissing.common.Vec2
import gay.menkissing.common.algebras.given

object Day03 extends Problem:
  type Input = Grid[Boolean]
  type Output = Int

  def input = FileIO.getInput(2026, 3)

  def parse(str: String): Grid[Boolean] = Grid.fromString(str.trim)(_ == '#')

  def testForSquaresP2
    (grid: Grid[Boolean], at: Vec2[Int], validRotations: List[Vec2[Int]]): Int =
    // More or less we only want to capture rotations within (BUT NOT INCLUDING) 90 degrees
    // We only ever want ONE point on each square to match said square
    // OBVIOUSLY, run & fall must be positive (fall can be zero, but run CANNOT be zero)
    def testRotation(v: Vec2[Int]): Boolean =
      grid.getOrElse(at + v, false) &&
        grid.getOrElse(at.x - v.y, at.y + v.x, false) &&
        grid.getOrElse(at.x - v.y + v.x, at.y + v.y + v.x, false)
    val res =
      if !grid(at) then 0
      else validRotations.count(testRotation)
    res

  def testForSquares(grid: Grid[Boolean], at: Vec2[Int]): Int =
    if !grid(at) then 0
    // if edge, skip
    else if at.x + 1 == grid.width || at.y + 1 == grid.height then 0
    else
      val distances = (at.x + 1 until grid.width).filter(x => grid(x, at.y))
        .map(it => it - at.x)
      distances.count: distance =>
        grid.getOrElse(at.x, at.y + distance, false) &&
          grid.getOrElse(at.x + distance, at.y + distance, false)

  def part1(input: Grid[Boolean]): Int =
    val height = input.height
    val width = input.width
    // using .mapN instead of parMapN on purpose!
    ((0 until width).toList, (0 until height).toList)
      .mapN((x, y) => testForSquares(input, Vec2(x, y))).sum

  // whatever.
  def part2(input: Grid[Boolean]): Int =
    // tupled, not parTupled!
    val validRotations =
      (
        (0 until input.width).toList,
        (1 until input.height).toList
      ).mapN(Vec2.apply)

    ((0 until input.width).toList, (0 until input.height).toList)
      .mapN((x, y) => testForSquaresP2(input, Vec2(x, y), validRotations)).sum

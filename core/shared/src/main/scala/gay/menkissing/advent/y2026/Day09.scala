package gay.menkissing.advent
package y2026

import gay.menkissing.common.Grid
import gay.menkissing.common.{Direction2D, Vec2}
import gay.menkissing.common.algebras.given

import cats.syntax.all.*
import cats.Show

object Day09 extends Problem:
  type Input = Grid[Piece]
  type Output = Long

  enum PresentTrace(val dir1: Direction2D, val dir2: Direction2D):
    case Vertical extends PresentTrace(Direction2D.Up, Direction2D.Down)
    case Horizontal extends PresentTrace(Direction2D.Left, Direction2D.Right)
    case CornerF extends PresentTrace(Direction2D.Down, Direction2D.Right)
    case Corner7 extends PresentTrace(Direction2D.Left, Direction2D.Down)
    case CornerL extends PresentTrace(Direction2D.Up, Direction2D.Right)
    case CornerJ extends PresentTrace(Direction2D.Up, Direction2D.Left)

    def hasConnection(dir: Direction2D): Boolean = dir1 == dir || dir2 == dir

    def rating: Int =
      this match
        case Vertical   => 2
        case Horizontal => 3
        case CornerF    => 5
        case Corner7    => 7
        case CornerL    => 11
        case CornerJ    => 13

  given Show[PresentTrace] =
    _ match
      case PresentTrace.Vertical   => "|"
      case PresentTrace.Horizontal => "-"
      case PresentTrace.CornerF    => "F"
      case PresentTrace.Corner7    => "7"
      case PresentTrace.CornerL    => "L"
      case PresentTrace.CornerJ    => "J"

  enum Piece:
    case Obstruction
    case Missing
    case Present(trace: PresentTrace)

    def possiblyConnectsTo(dir: Direction2D, that: Piece): Boolean =
      this match
        case Obstruction => false
        case Missing     =>
          that match
            case Obstruction    => false
            case Missing        => true
            case Present(trace) => trace.hasConnection(dir.reverse)
        case Present(trace) =>
          trace.hasConnection(dir) && that.match
            case Obstruction     => false
            case Missing         => true
            case Present(trace2) => trace2.hasConnection(dir.reverse)

  given Show[Piece] =
    _ match
      case Piece.Obstruction    => "#"
      case Piece.Missing        => "."
      case Piece.Present(trace) => trace.show

  def input = FileIO.getInput(2026, 9)

  def parse(str: String): Grid[Piece] =
    Grid.fromString(str.trim):
      case '#' => Piece.Obstruction
      case '.' => Piece.Missing
      case '|' => Piece.Present(PresentTrace.Vertical)
      case '-' => Piece.Present(PresentTrace.Horizontal)
      case 'F' => Piece.Present(PresentTrace.CornerF)
      case '7' => Piece.Present(PresentTrace.Corner7)
      case 'L' => Piece.Present(PresentTrace.CornerL)
      case 'J' => Piece.Present(PresentTrace.CornerJ)

  def tryPlaceTrace
    (grid: Grid[Piece], piece: Piece, pos: Vec2[Int]): (Piece, Boolean) =
    if piece != Piece.Missing then (piece, false)
    else
      val neighbors =
        Direction2D.values
          .map(it => (it, grid.getOrElse(pos.offset(it), Piece.Obstruction)))
          .toList
          .filter((d, p) => p.possiblyConnectsTo(d.reverse, Piece.Missing))
      val len = neighbors.lengthCompare(2)
      if len == 0 then
        // WE'VE DONE IT!!!!
        val dir1 :: dir2 :: Nil = neighbors.map(_._1).runtimeChecked
        val value =
          PresentTrace.values
            .find(it => it.hasConnection(dir1) && it.hasConnection(dir2)).get
        (Piece.Present(value), true)
      else if neighbors.count(_ != Piece.Missing) > 1 then
        // If there are 2 pieces that aren't missing we can connect to then easy peasy
        val goodNeighbors = neighbors.filter(_._2 != Piece.Missing)
        goodNeighbors.map(_._1) match
          case dir1 :: dir2 :: Nil =>
            val value =
              PresentTrace.values
                .find(it => it.hasConnection(dir1) && it.hasConnection(dir2))
                .get
            (Piece.Present(value), true)
          case _ => (piece, false)
      else (piece, false)

  def gradeGrid(grid: Grid[Piece]): Long =
    grid.zipWithIndices.foldLeft(0L):
      case (c, (piece, pos)) =>
        piece match
          case Piece.Present(trace) =>
            c + trace.rating * (1L + pos.y + pos.x * 1000L)
          case _ => c

  def simpleP1(input: Grid[Piece]): Grid[Piece] =
    Iterator.iterate((input, true)): (grid, _) =>
      var addedTraces = false
      val g =
        grid.mapWithIndex: (pos, piece1) =>
          val (piece, b) = tryPlaceTrace(grid, piece1, pos)
          addedTraces = addedTraces || b
          piece
      (g, addedTraces)
    .dropWhile(_._2).next()._1
  def part1(input: Grid[Piece]): Long =
    val grid = simpleP1(input)
    //println(grid.show)
    gradeGrid(grid)

  def part2(input: Grid[Piece]): Long =
    val grid = simpleP1(input)
    ???

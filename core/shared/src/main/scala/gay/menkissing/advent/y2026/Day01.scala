package gay.menkissing.advent
package y2026

object Day01 extends Problem:
  type Input = List[Int]
  type Output = Int

  def input = FileIO.getInput(2026, 1)

  def parse(str: String): List[Int] = str.linesIterator.map(_.toInt).toList

  def countOld(ls: List[Int]): Map[Int, Int] =
    ls.foldLeft(Map.empty[Int, Int]): (m, item) =>
      m.updatedWith(item):
        case Some(v) => Some(v + 1)
        case None    => Some(1)

  def count(ls: List[Int]): Map[Int, Int] =
    ls.groupMapReduce(identity)(_ => 1)(_ + _)
  def part1(input: List[Int]): Int =
    count(input).toList.sortBy(_._2)(using Ordering[Int].reverse).take(3)
      .map(_._1).product

  def part2(input: List[Int]): Int =
    count(input).toList.sortBy(_._2).take(3).map(_._1).product

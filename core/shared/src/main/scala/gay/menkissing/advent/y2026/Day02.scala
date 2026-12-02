package gay.menkissing.advent
package y2026

import gay.menkissing.common.rem

object Day02 extends Problem:
  type Input = String
  type Output = Int

  def input = FileIO.getInput(2026, 2)

  def parse(str: String): String = str.trim

  def count[A](ls: Seq[A]): Map[A, Int] =
    ls.groupMapReduce(identity)(_ => 1)(_ + _)

  val cycle = "roygbv"
  def part1(input: String): Int =
    input.foldLeft(('r', 0)):
      case ((cur, distance), target) =>
        val curIdx = cycle.indexOf(cur)
        val nextIdx = cycle.indexOf(target)
        val movement = if curIdx == nextIdx then 6 else (nextIdx - curIdx) rem 6
        // println(s"movement of $movement from $cur to $target")
        (target, distance + movement)
    ._2

  def useItem(freq: Map[Char, Int], c: Char): Map[Char, Int] =
    freq.updatedWith(c):
      case Some(v) => Option.when(v > 1)(v - 1)
  def part2(input: String): Int =
    val freq = count(input)
    Iterator.iterate((freq, 'r', 0)):
      case (freq, cur, distance) =>
        val idx = cycle.indexOf(cur)
        val (nextTarget, added) = (0 until 6)
          .map(it => (cycle((idx - it) rem 6), 6 - it)).find: (c, v) =>
            freq.contains(c)
          .get
        (useItem(freq, nextTarget), nextTarget, distance + added)
    .dropWhile(_._1.nonEmpty).next()._3

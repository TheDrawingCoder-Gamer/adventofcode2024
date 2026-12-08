package gay.menkissing.advent
package y2026

import scala.collection.immutable.NumericRange

import gay.menkissing.common.IntSequences.triangleNumber

object Day08 extends Problem:
  type Input = (seed: String, start: Int, length: Int)
  type Output = String

  def input = FileIO.getInput(2026, 8)

  def parse(str: String): Input =
    str.trim.linesIterator.toList match
      case s"Seed: $seed" :: s"Password start: $start" ::
          s"Password length: $len" :: Nil =>
        (seed = seed, start = start.toInt, length = len.toInt)
      case _ => ???

  def process(seed: String, cap: Int): String =
    Iterator.iterate((seed, 1)): (in, stepN) =>
      val slice = in.slice(stepN - 1, stepN - 1 + stepN)
      (in + slice.reverse, stepN + 1)
    .dropWhile(_._1.length < cap).next()._1

  def part1(input: Input): String =
    process(input.seed, input.length + input.start)
      .slice(input.start - 1, input.start - 1 + input.length)

  def part2(input: Input): String =

    // We kinda need to work backwards here - we can't generate the string first
    val lengthAt = (0 until Int.MaxValue).view
      .map(it => input.seed.length + triangleNumber(it).toLong)
    def letter(x: Long): Char =
      if x <= input.seed.length.toLong then input.seed((x - 1).toInt)
      else
        // Find the length that our char would fall into
        val n = (1 to Int.MaxValue).view.map(lengthAt(_)).search(x)
          .insertionPoint + 1L
        letter(n + lengthAt(n.toInt) - x)
    val actualStart = input.start.toLong + 100000000000000L
    NumericRange(actualStart, actualStart + input.length.toLong, 1L).map(letter)
      .mkString("")

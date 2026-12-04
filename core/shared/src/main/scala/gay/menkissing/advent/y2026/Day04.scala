package gay.menkissing.advent
package y2026

import gay.menkissing.common.rem

object Day04 extends Problem:
  type Input = List[String]
  type Output = Int

  def input = FileIO.getInput(2026, 4)

  def parse(str: String): List[String] = str.trim.linesIterator.toList

  def count[A](ls: Seq[A]): Map[A, Int] =
    ls.groupMapReduce(identity)(_ => 1)(_ + _)

  def combineEq(left: String, right: String): Option[String] =
    val r =
      left.zip(right).map:
        case (l, '?') => l
        case ('?', r) => r
        case (l, r)   => if l == r then l else 'X'
      .mkString("", "", "")
    Option.when(!r.contains('X'))(r)

  def eqWithWildcard(left: String, right: String): Boolean =
    // NOTE: We are using zip raw, which will only go as far as the shorter input
    // HOWEVER, this is actually desireable!
    left.zip(right).forall:
      case (_, '?') => true
      case ('?', _) => true
      case (l, r)   => l == r

  def minLine(line: String): Int =
    // Trivial case: If completely unknown use an arbitrary character
    if line.forall(_ == '?') then 1
    else
      // Remainder cases: constraints are actually pressent
      (1 to line.length).find: len =>
        val iter = line.grouped(len)
        val first = iter.next()
        iter.foldLeft(Option(first)):
          case (Some(v), item) => combineEq(v, item)
          case (None, _)       => None
        .isDefined
      .getOrElse(line.length)
  def part1(input: List[String]): Int =
    // println(minLine(input.head))
    input.map(minLine).sum

  def part2(input: List[String]): Int =
    val real = input.mkString("")
    minLine(real)

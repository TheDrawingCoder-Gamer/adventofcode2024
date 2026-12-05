package gay.menkissing.advent
package y2026

import cats.syntax.all.*
import cats.*
import gay.menkissing.common.bfsFoldl
import cats.data.Ior
import scala.collection.mutable
object Day05 extends Problem:

  type Input = List[Command]
  type Output = Int

  enum Command:
    case Append(x: Int)
    case Multiply(x: Int)
    case Divide(x: Int)
    case Replace(from: Int, to: Int)
    case Octal
    case Backspace

    def perform(on: Int): Int =
      val result =
        this match
          case Append(x) =>
            // failsafe - can't append to a number with more than 4 digits
            if on > 999 then on
            else if on == 0 then x
            else (on.toString + x.toString).toInt
          case Multiply(x)       => on * x
          case Divide(x)         => math.floorDiv(on, x)
          case Replace(from, to) =>
            on.toString.replaceAllLiterally(from.toString, to.toString).toInt
          case Octal     => on.toOctalString.toInt
          case Backspace =>
            val newValue = on.toString.dropRight(1)
            if newValue.isEmpty then 0
            else newValue.toInt
      if result > 9999 then on
      else result

  def input = FileIO.getInput(2026, 5)

  def parse(str: String): List[Command] =
    str.trim.split(" ").map:
      case s"[*$s]"    => Command.Multiply(s.toInt)
      case s"[/$s]"    => Command.Divide(s.toInt)
      case s"[$f->$t]" => Command.Replace(f.toInt, t.toInt)
      case s"[oct]"    => Command.Octal
      case s"[bksp]"   => Command.Backspace
      case s"[$s]"     => Command.Append(s.toInt)
    .toList

  def part1(input: List[Command]): Int =
    (Set[Int](0) ++ input.map(_.perform(0)) ++ (input, input).tupled
      .map((x, y) => y.perform(x.perform(0))) ++ (input, input, input).tupled
      .map((x, y, z) => z.perform(y.perform(x.perform(0)))))
      .sum // toSet.sum on purpose!

  def part2(input: List[Command]): Int =
    def bfsWokel(f: Int => Iterable[Int]): Int =
      val result = mutable.Set(0)
      result.sizeHint(9999)
      val queue = mutable.Queue(0)
      while queue.nonEmpty do
        val r = f(queue.dequeue())

        queue.enqueueAll(r.filterNot(result.apply))
        result.addAll(r)
      result.sum
    // im gonna try breadth first search?
    bfsWokel: cur =>
      input.map(_.perform(cur)).filter(_ != cur)

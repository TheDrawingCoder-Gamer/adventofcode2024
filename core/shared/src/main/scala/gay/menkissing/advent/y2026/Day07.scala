package gay.menkissing.advent
package y2026

import gay.menkissing.common.Vec2
import gay.menkissing.common.algebras.given
import gay.menkissing.common.ThisShouldntHappenError
import scala.collection.mutable

object Day07 extends Problem:
  type Input = List[(String, EntryValue)]
  type Output = Vec2[Int]

  enum EntryValue:
    case Pinned(to: Vec2[Int])
    case Relative(from: String, by: Vec2[Int])
    case Between(from: String, to: String)

  def input = FileIO.getInput(2026, 7)

  def parse(str: String): Input =
    str.trim.linesIterator.map:
      case s"$s is at $x,$y" => s -> EntryValue.Pinned(Vec2(x.toInt, y.toInt))
      case s"$s is $x,$y from $f" =>
        // "+1".toInt == 1 (for some reason)
        // not complaining!
        s -> EntryValue.Relative(f, Vec2(x.toInt, y.toInt))
      case s"$s is between $x and $y" => s -> EntryValue.Between(x, y)
    .toList

  enum EntryExpr:
    case Value(of: Vec2[Int])
    case Unknown(of: String)
    case Relative(from: EntryExpr, by: Vec2[Int])
    case Between(from: EntryExpr, to: EntryExpr)

    // return one that has as many branches cut off as possible
    def simplify(): EntryExpr =
      this.tryEvaluate() match
        case Some(v) => Value(v)
        case None    =>
          this match
            // can't simplify an unknown
            case Unknown(_) => this
            case Value(of)  =>
              throw ThisShouldntHappenError(
                "if this is a value then evaluation is always successful"
              )
            case Relative(from, by) => Relative(from.simplify(), by)
            case Between(from, to)  => Between(from.simplify(), to.simplify())

    def tryEvaluate(): Option[Vec2[Int]] =
      this match
        case Unknown(_)         => None
        case Value(of)          => Some(of)
        case Relative(from, by) => from.tryEvaluate().map(_ + by)
        case Between(from, to)  =>
          for
            f <- from.tryEvaluate()
            t <- to.tryEvaluate()
          yield f + (t - f).map(_ / 2)

    // stackmaxxing
    def evaluate(): Vec2[Int] =
      this match
        case Unknown(of)        => ???
        case Value(of)          => of
        case Relative(from, by) => from.evaluate() + by
        case Between(from, to)  =>
          val f = from.evaluate()
          val t = to.evaluate()
          f + (t - f).map(_ / 2)

  object EntryExpr:

    def build(map: Map[String, EntryValue], name: String): EntryExpr =
      val self = map(name)
      def lookupConvert(name: String): EntryExpr =
        map.get(name).map(convert).getOrElse(EntryExpr.Unknown(name))
      def convert(value: EntryValue): EntryExpr =
        value match
          case EntryValue.Pinned(to)         => EntryExpr.Value(to)
          case EntryValue.Relative(from, by) =>
            EntryExpr.Relative(lookupConvert(from), by)
          case EntryValue.Between(from, to) =>
            EntryExpr.Between(lookupConvert(from), lookupConvert(to))
      convert(self)

  def part1(input: Input): Vec2[Int] =
    // LALALA I CANT HEAR YOU
    val map = input.toMap
    val tree = EntryExpr.build(map, "SHOVEL")
    tree.evaluate()

  def part2(input: Input): Vec2[Int] =
    // .................
    // we need to be able to combine entry expressions up to 3 times, based on my input
    // My observations of the input:
    // Union of `between` where they share an between (thus making two equivilant)
    // Union of `relative` where they share an offset (thus making two equivilant)
    // Other unions that _un_ alias two ids (union of relative with diff offsets)
    // Other unions that seemingly do nothing? (union of between with no overlap)
    println(input.groupMapReduce(_._1)(_ => 1)(_ + _).filter(_._2 > 1))
    val mutPoints = mutable.Map.empty[String, Vec2[Int]]
    val pointAliases = mutable.Map.empty[String, Set[String]]
    val constraints = mutable.Map.empty[String, Set[EntryValue]]
    val evilInput = input.to(mutable.ListBuffer)
    evilInput.foreach:
      case (name, EntryValue.Pinned(to)) => mutPoints(name) = to
      case _                             => ()
    evilInput.filterInPlace(it => !mutPoints.contains(it._1))
    var found = true
    // this is the simple stuff (?)
    while found do
      found = false
      evilInput.foreach:
        case (name, EntryValue.Relative(from, by))
            if mutPoints.contains(name) && !mutPoints.contains(from) =>
          found = true
          mutPoints(from) = mutPoints(name) - by
        case (name, EntryValue.Relative(from, by))
            if mutPoints.contains(from) && !mutPoints.contains(name) =>
          found = true
          mutPoints(name) = mutPoints(from) + by
        // if exactly two are present...
        case (name, EntryValue.Between(from, to))
            if List(
              mutPoints.contains(name),
              mutPoints.contains(from),
              mutPoints.contains(to)
            ).count(identity) == 2 =>
          found = true
          (mutPoints.get(name), mutPoints.get(from), mutPoints.get(to)) match
            case (None, Some(f), Some(t)) =>
              mutPoints(name) = f + (t - f).map(_ / 2)
            case (Some(n), Some(f), None) => mutPoints(to) = n + (f - n) * 2
            case (Some(n), None, Some(t)) => mutPoints(from) = n + (t - n) * 2
            case _                        => ()
        case _ => ()
      // evilInput.filterInPlace(it => !mutPoints.contains(it._1))

    val updatedMap =
      input.toMap.concat(mutPoints.map((x, y) => (x, EntryValue.Pinned(y))))
    println(mutPoints)
    val tree = EntryExpr.build(updatedMap, "X")
    println(tree.simplify())
    println(evilInput)
    ???

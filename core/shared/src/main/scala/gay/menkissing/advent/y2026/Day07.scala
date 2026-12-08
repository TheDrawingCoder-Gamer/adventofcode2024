package gay.menkissing.advent
package y2026

import gay.menkissing.common.Vec2
import gay.menkissing.common.algebras.given
import gay.menkissing.common.ThisShouldntHappenError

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

  //
  type Row = Map[String, Double]
  type Matrix = Map[String, Row]

  inline val _X = "#X"
  inline val _Y = "#Y"
  inline val Epsilon = 1.0e-10

  // Gauss solver that I totally wrote myself (thanks merlin!)
  extension (self: Row)
    def eliminate(variable: String, coefficients: Row): Row =
      val value = self.getOrElse(variable, 0.0)
      if value.abs < Epsilon then self
      else
        coefficients.foldLeft(self):
          case (equation, (a, v)) =>
            equation.updated(a, equation.getOrElse(a, 0.0) - value * v)

  extension (self: Matrix)
    def add(constraint: Row): Matrix =
      val row = self.foldLeft(constraint)(_.eliminate.tupled(_))
      row.find((variable, value) =>
        !variable.startsWith("#") && value.abs >= Epsilon
      ).fold(self): (pivot, value) =>
        val normalized = row.view.mapValues(_ / value).toMap
        self.view.mapValues(_.eliminate(pivot, normalized)).toMap +
          (pivot -> normalized)

  def toMatrix(input: List[(String, EntryValue)]): Matrix =
    val constraints =
      input.map: (a, value) =>
        value match
          case EntryValue.Pinned(to) =>
            // A = V, shrimple
            Map(a -> 1.0, _X -> to.x.toDouble, _Y -> to.y.toDouble)
          case EntryValue.Relative(b, by) =>
            // A - B = V
            Map(a -> 1.0, b -> -1.0, _X -> by.x.toDouble, _Y -> by.y.toDouble)
          case EntryValue.Between(b, c) =>
            // A = (B + C) / 2
            // 2A = B + C
            // 2A - B - C = 0
            Map(a -> 2.0, b -> -1.0, c -> -1.0, _X -> 0.0, _Y -> 0.0)
    constraints.foldLeft(Map.empty[String, Row])(_.add(_))

  def location(input: Input, s: String): Vec2[Int] =
    val matrix = toMatrix(input)
    if matrix(s)
        .exists((a, b) => a != s && !a.startsWith("#") && b.abs >= Epsilon)
    then throw Error("Unsolvable")
    Vec2(matrix(s)(_X).toInt, matrix(s)(_Y).toInt)

  def part2(input: Input): Vec2[Int] =
    // Solvermaxxing
    location(input, "X")

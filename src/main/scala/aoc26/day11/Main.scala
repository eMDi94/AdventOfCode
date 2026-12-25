package aoc26.day11

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val operations = parseFile("aoc26/day11/input.txt")
  val result = operations.foldLeft(2026L)((accumulator, operation) =>
    operation.forward(accumulator)
  )
  println(s"The result of part 1 is ${result}")

@main def part2(): Unit =
  val operations = parseFile("aoc26/day11/input.txt")
  val everyId = Seq(Piece(-Piece.Infinity, Piece.Infinity, 1L))
  val pieces = operations.foldLeft(everyId): (pieces, operation) =>
    Piece.merge(pieces.flatMap(operation.forward))
  val result = pieces.find(_.contains(2026L)).fold(0L)(_.count)
  println(s"The result of part 2 is ${result}")

case class Piece(from: Long, to: Long, count: Long):
  def contains(value: Long): Boolean = from <= value && value <= to
  def isEmpty: Boolean = from > to

object Piece:
  val Infinity: Long = 1_000_000_000_000_000_000L

  def merge(pieces: Seq[Piece]): Seq[Piece] =
    val boundaries = pieces.flatMap(p => Seq(p.from, p.to + 1)).distinct.sorted
    boundaries
      .zip(boundaries.tail)
      .flatMap: (start, next) =>
        val count = pieces.filter(_.contains(start)).map(_.count).sum
        Option.when(count > 0)(Piece(start, next - 1, count))
      .foldLeft(Vector.empty[Piece]): (merged, piece) =>
        merged.lastOption match
          case Some(last)
              if last.count == piece.count && last.to + 1 == piece.from =>
            merged.init :+ last.copy(to = piece.to)
          case _ => merged :+ piece

enum Operation:
  def condition: Option[Condition]
  case Add(val adder: Long, val condition: Option[Condition] = None)
  case Subtract(val subtractee: Long, val condition: Option[Condition] = None)

  def forward(accumulator: Long): Long = this match
    case Add(adder, condition) if condition.forall(_.forward(accumulator)) =>
      accumulator + adder
    case Subtract(subtractee, condition)
        if condition.forall(_.forward(accumulator)) =>
      subtractee - accumulator
    case _ => accumulator

  def forward(piece: Piece): Seq[Piece] =
    val (runs, skips) = condition.fold[(Option[Piece], Option[Piece])](
      (Some(piece), None)
    )(_.split(piece))
    runs.map(move).toSeq ++ skips

  private def move(piece: Piece): Piece = this match
    case Add(adder, _) =>
      piece.copy(from = piece.from + adder, to = piece.to + adder)
    case Subtract(subtractee, _) =>
      piece.copy(from = subtractee - piece.to, to = subtractee - piece.from)

enum Condition:
  case GreaterThan(val value: Long)
  case LesserThan(val value: Long)

  def forward(forwarded: Long): Boolean = this match
    case GreaterThan(value) => forwarded > value
    case LesserThan(value)  => forwarded < value

  def split(piece: Piece): (Option[Piece], Option[Piece]) =
    val (holds, fails) = this match
      case GreaterThan(value) =>
        (
          piece.copy(from = piece.from max (value + 1)),
          piece.copy(to = piece.to min value)
        )
      case LesserThan(value) =>
        (
          piece.copy(to = piece.to min (value - 1)),
          piece.copy(from = piece.from max value)
        )
    (Option.unless(holds.isEmpty)(holds), Option.unless(fails.isEmpty)(fails))

object Condition:
  def unapply(s: String): Option[Condition] = PartialFunction.condOpt(s):
    case s"if acc < ${L(value)}" => Condition.LesserThan(value)
    case s"if acc > ${L(value)}" => Condition.GreaterThan(value)

object L:
  def unapply(s: String): Option[Long] =
    s.toLongOption

type Operations = Seq[Operation]

def parseFile(file: String): Operations =
  Using.resource(Source.fromResource(file)): source =>
    source
      .getLines()
      .map:
        case s"acc = acc + ${L(adder)}" => Operation.Add(adder)
        case s"acc = acc + ${L(adder)} ${Condition(condition)}" =>
          Operation.Add(adder, Some(condition))
        case s"acc = ${L(subtractee)} - acc" => Operation.Subtract(subtractee)
        case s"acc = ${L(subtractee)} - acc ${Condition(condition)}" =>
          Operation.Subtract(subtractee, Some(condition))
      .toSeq

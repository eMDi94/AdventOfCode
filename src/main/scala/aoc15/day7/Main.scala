package aoc15.day7

import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  val circuit = parseFile("aoc15/day7/input.txt")
  val result = circuit("a")
  println(s"The result for part 1 is $result")

@main def part2(): Unit =
  val (_, result) =
    Iterator
      .iterate((parseFile("aoc15/day7/input.txt"), Option.empty[Int]), 3):
        accumulator =>
          val (circuit, _) = accumulator
          val result = circuit("a")
          (
            circuit.copy(expressions =
              circuit.expressions
                .updated("b", Expression.Assign(Operand.Literal(result)))
            ),
            Some(result)
          )
      .toList
      .last

  println(s"The result for part 2 is ${result.get}")

case class Circuit(expressions: Map[Id, Expression]):
  private type Cache = Map[Id, Int]

  def apply(wire: Id): Int =
    evalExpr(expressions(wire), Map.empty)._1

  private def evalOperand(operand: Operand, cache: Cache): (Int, Cache) =
    operand match
      case Operand.Wire(name)     => evalWire(name, cache)
      case Operand.Literal(value) => (value, cache)

  private def evalWire(wire: Id, cache: Cache): (Int, Cache) =
    cache.get(wire) match
      case None =>
        val (value, updatedCache) = evalExpr(expressions(wire), cache)
        (value, updatedCache.updated(wire, value))
      case Some(value) => (value, cache)

  private def evalExpr(expr: Expression, cache: Cache): (Int, Cache) =
    expr match
      case Expression.Assign(operand) =>
        evalOperand(operand, cache)
      case Expression.And(op1, op2) =>
        binaryEval(op1, op2, cache)((value1, value2) =>
          (value1 & value2) & 0xffff
        )
      case Expression.Or(op1, op2) =>
        binaryEval(op1, op2, cache)((value1, value2) =>
          (value1 | value2) & 0xffff
        )
      case Expression.Not(op) =>
        unaryEval(op, cache)(value => (~value) & 0xffff)
      case Expression.Shift(op, shiftValue, direction) =>
        val operator = (value: Int) =>
          (if direction == Direction.Left then value << shiftValue
           else value >>> shiftValue) & 0xffff
        unaryEval(op, cache)(operator)

  private def binaryEval(left: Operand, right: Operand, cache: Cache)(
      fn: (Int, Int) => Int
  ): (Int, Cache) =
    val (leftResult, cacheFirst) = evalOperand(left, cache)
    val (rightResult, cacheSecond) = evalOperand(right, cacheFirst)

    (fn(leftResult, rightResult), cacheSecond)

  private def unaryEval(operand: Operand, cache: Cache)(
      fn: Int => Int
  ): (Int, Cache) =
    val (result, updatedCache) = evalOperand(operand, cache)

    (fn(result), updatedCache)

enum Operand:
  case Wire(name: Id)
  case Literal(value: Int)

enum Expression:
  case Assign(operand: Operand)
  case And(op1: Operand, op2: Operand)
  case Or(op1: Operand, op2: Operand)
  case Not(op: Operand)
  case Shift(op: Operand, value: Int, direction: Direction)

object Expression:
  def unapply(string: String): Option[Expression] =
    string match
      case s"${Operand(op1)} AND ${Operand(op2)}" =>
        Some(Expression.And(op1, op2))
      case s"${Operand(op1)} OR ${Operand(op2)}" =>
        Some(Expression.Or(op1, op2))
      case s"NOT ${Operand(op)}" => Some(Expression.Not(op))
      case s"${Operand(op)} LSHIFT ${Literal(value)}" =>
        Some(Expression.Shift(op, value, Direction.Left))
      case s"${Operand(op)} RSHIFT ${Literal(value)}" =>
        Some(Expression.Shift(op, value, Direction.Right))
      case s"${Operand(op)}" =>
        Some(Expression.Assign(op))
      case _ => None

type Id = String

enum Direction:
  case Right, Left

object Operand:
  def unapply(string: String): Option[Operand] =
    string.toIntOption
      .map(int => Operand.Literal(int & 0xffff))
      .orElse(Some(Operand.Wire(string)))

object Literal:
  def unapply(string: String): Option[Int] =
    string.toIntOption

def parseFile(file: String): Circuit =
  Using.resource(Source.fromResource(file)): source =>
    Circuit(source.getLines().map(parseLine).toMap)

def parseLine(line: String): (Id, Expression) =
  line match
    case s"${Expression(expression)} -> $wire" => (wire, expression)

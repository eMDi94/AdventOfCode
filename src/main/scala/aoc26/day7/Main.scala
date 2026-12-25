package aoc26.day7

import scala.util.Using
import scala.io.Source
import scala.util.Try
import scala.util.Failure
import scala.util.Success

@main def solution(): Unit =
  parseFile("aoc26/day7/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(equations) =>
      val solved = equations.foldLeft(Map.empty[Id, Equation]):
        (solved, equation) =>
          val reduced = solved.foldLeft(equation):
            case (eq, (id, form)) => eq.substitute(id, form)

          reduced.coefficients.headOption match
            case Some((id, k)) =>
              val form = reduced * (Rational(BigInt(1)) / k)
              solved.view.mapValues(_.substitute(id, form)).toMap + (id -> form)
            case None => solved

      List(("part1", "SHOVEL"), ("part2", "X")).foreach: item =>
        val (part, search) = item
        solved.get(search) match
          case Some(Equation(_, (x, y))) =>
            println(s"$part: The solution is $x,$y")
          case None => println(s"$part: cannot find id $search")

case class Equation(coefficients: Map[Id, Rational], rhs: (Rational, Rational)):
  def *(multiplier: Rational): Equation =
    Equation(
      coefficients.map((key, value) => (key, value * multiplier)),
      (rhs._1 * multiplier, rhs._2 * multiplier)
    )

  def -(other: Equation): Equation =
    val newCoefficients = other.coefficients.foldLeft(coefficients):
      (acc, item) =>
        val (key, value) = item
        val newValue = acc.getOrElse(key, Rational.zero) - value
        if newValue.isZero then acc.removed(key)
        else acc + (key -> newValue)
    Equation(newCoefficients, (rhs._1 - other.rhs._1, rhs._2 - other.rhs._2))

  def substitute(id: Id, solved: Equation): Equation =
    coefficients.get(id) match
      case Some(k) => this - solved * k
      case None    => this

type Id = String

case class Rational private (num: BigInt, den: BigInt = 1):
  def +(other: Rational): Rational =
    Rational(num * other.den + other.num * den, den * other.den)
  def -(other: Rational): Rational =
    Rational(num * other.den - other.num * den, den * other.den)
  def *(other: Rational): Rational = Rational(num * other.num, den * other.den)
  def /(other: Rational): Rational = Rational(num * other.den, den * other.num)
  def isZero: Boolean = num == 0
  override def toString(): String =
    if den == 1 then num.toString else s"$num/$den"

object Rational:
  def apply(num: BigInt, den: BigInt = 1): Rational =
    require(den != 0, "denominator is 0")
    val g = num.gcd(den) * den.signum
    new Rational(num / g, den / g)

  val zero: Rational = Rational(0)

object R:
  def unapply(s: String): Option[Rational] =
    Try(BigInt(s)).map(Rational(_)).toOption

def parseFile(file: String): Try[List[Equation]] =
  Using.resource(Source.fromResource(file)): source =>
    source.getLines().map(parseLine).toList.sequence

def parseLine(line: String): Try[Equation] =
  line match
    case s"$id is at ${R(x)},${R(y)}" =>
      Success(Equation(Map(id -> Rational(BigInt(1))), (x, y)))
    case s"$id is between $point1 and $point2" =>
      Success(
        Equation(
          Map(
            id -> Rational(BigInt(2)),
            point1 -> Rational(BigInt(-1)),
            point2 -> Rational(BigInt(-1))
          ),
          (Rational(BigInt(0)), Rational(BigInt(0)))
        )
      )
    case s"$id is ${R(x)},${R(y)} from $point" =>
      Success(
        Equation(
          Map(
            id -> Rational(BigInt(1)),
            point -> Rational(BigInt(-1))
          ),
          (x, y)
        )
      )
    case _ => Failure(new Throwable(s"Cannot parse $line"))

extension [T](list: List[Try[T]])
  def sequence: Try[List[T]] =
    list.foldRight(Try(List.empty)): (item, acc) =>
      for
        a <- item
        as <- acc
      yield a :: as

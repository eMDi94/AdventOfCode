package aoc26.day8

import scala.util.Using
import scala.io.Source
import scala.util.Try
import scala.util.Success
import scala.util.Failure
import scala.annotation.tailrec

@main def part1(): Unit =
  parseFile("aoc26/day8/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(input) =>
      val result = Iterator
        .iterate((input.seed, 1)): item =>
          val (expandedPassword, iteration) = item
          (
            expandedPassword ++ expandedPassword
              .slice(
                iteration - 1,
                iteration * 2 - 1
              )
              .reverse,
            iteration + 1
          )
        .find(item => item._1.length >= input.passwordEnd)
        .map(item =>
          item._1.slice(input.passwordStart - 1, input.passwordEnd - 1)
        )
      result match
        case Some(value) => println(s"The result for part 1 is $value")
        case None        => println("Result cannot be computed")

@main def part2(): Unit =
  parseFile("aoc26/day8/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(input) =>
      val extra = 1_000_000_000_000_00L
      val password =
        (input.passwordStart + extra until input.passwordStart + input.passwordLength + extra)
          .foldLeft(""): (password, position) =>
            val newChar = Iterator
              .iterate(position): index =>
                val iter =
                  Math
                    .round(Math.sqrt((index - input.seed.length).toDouble * 2))
                    .toLong
                input.seed.length + (iter * (iter + 3)) / 2 - index
              .find(index => index - 1 < input.seed.length)
              .map(index => input.seed(index.toInt - 1))
              .get
            password + newChar
      println(s"The solution for part 2 is $password")

case class Input(seed: String, passwordStart: Int, passwordLength: Int):
  val passwordEnd: Int = passwordStart + passwordLength

def parseFile(file: String): Try[Input] =
  Using.resource(Source.fromResource(file)): source =>
    source.getLines().mkString("\n") match
      case s"Seed: $seed\nPassword start: ${I(passwordStart)}\nPassword length: ${I(passwordLength)}" =>
        Success(Input(seed, passwordStart, passwordLength))
      case _ => Failure(new Throwable("Unable to read file"))

extension [A](fn: (A, Int) => A)
  def repeatUntil(condition: A => Boolean): A => A =
    @tailrec
    def loop(input: A, iteration: Int): A =
      val result = fn(input, iteration)
      if condition(result) then result
      else loop(result, iteration + 1)

    loop(_, 1)

object I:
  def unapply(s: String): Option[Int] =
    s.toIntOption

package aoc26.day5

import scala.util.Try
import scala.util.Success
import scala.util.Failure
import scala.util.Using
import scala.io.Source

@main def part1(): Unit =
  readFile("aoc26/day5/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(instructions) =>
      val combinations =
        (1 to 3).flatMap(instructions.combinationsWithRepetition(_))
      val result = combinations
        .map: combInstructions =>
          val microwave = Microwave(0)
          microwave(combInstructions).display
        .distinct
        .sum

      println(s"The result of part 1 is ${result}")

@main def part2(): Unit =
  readFile("aoc26/day5/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(instructions) =>
      val memoizedMicrowave = MemoizedMicrowave()
      val result = memoizedMicrowave(instructions).map(_.display).sum
      println(s"The result of part 2 is $result")

type LimitFunction = (Int, Int) => Int

case class Microwave(display: Int):
  def apply(instructions: Instructions): Microwave =
    instructions match
      case instruction :: tail =>
        val newDisplay = instruction(display)
        copy(newDisplay)(tail)
      case Nil => this

case class MemoizedMicrowave(
    seen: Set[Int] = Set(0),
    frontier: Set[Int] = Set(0)
):
  def apply(instructions: Instructions): Set[Microwave] =
    frontier match
      case s if s.isEmpty => seen.map(Microwave(_))
      case _              =>
        val next = frontier.flatMap(num =>
          instructions.map(instruction => limitFn(instruction(num), num))
        ) -- seen

        MemoizedMicrowave(seen ++ next, next)(instructions)

  private val limitFn: LimitFunction = (currentValue, previousValue) =>
    if (currentValue < 10000) then currentValue else previousValue

type Instructions = Seq[Instruction]

enum Instruction:
  case Append(val num: Int)
  case Multiply(val num: Int)
  case Divide(val num: Int)
  case Replace(val src: Int, val dst: Int)
  case Octal
  case Back

  def apply(current: Int): Int =
    val f = this match
      case Append(num)       => append(_, num)
      case Multiply(num)     => multiply(_, num)
      case Divide(num)       => divide(_, num)
      case Replace(src, dst) => replace(_, src, dst)
      case Octal             => octal
      case Back              => back

    f(current)

  override def toString(): String =
    this match
      case Append(num)       => s"[$num]"
      case Multiply(num)     => s"[*$num]"
      case Divide(num)       => s"[/$num]"
      case Replace(src, dst) => s"[${src}->${dst}]"
      case Octal             => "[oct]"
      case Back              => "[bksp]"

  private def append(current: Int, valueToAppend: Int): Int =
    val factor = math.pow(10, valueToAppend.toString().size).toInt
    current * factor + valueToAppend

  private def multiply(current: Int, multiplier: Int): Int =
    current * multiplier

  private def divide(current: Int, divider: Int): Int =
    math.floor(current / divider.toFloat).toInt

  private def replace(current: Int, src: Int, dst: Int): Int =
    val currentString = current.toString()
    val (srcString, dstString) = (src.toString(), dst.toString())
    currentString.replaceAll(srcString, dstString).toInt

  private def octal(current: Int): Int =
    current.toOctalString.toInt

  private def back(current: Int): Int =
    current / 10

object Instruction:
  def fromString(command: String): Try[Instruction] =
    command match
      case "[oct]"             => Success(Instruction.Octal)
      case "[bksp]"            => Success(Instruction.Back)
      case s"[*$num]"          => Try(num.toInt).map(Instruction.Multiply(_))
      case s"[/$num]"          => Try(num.toInt).map(Instruction.Divide(_))
      case s"[${src}->${dst}]" =>
        for
          srcTry <- Try(src.toInt)
          dstTry <- Try(dst.toInt)
        yield Instruction.Replace(srcTry, dstTry)
      case s"[$num]" => Try(num.toInt).map(Instruction.Append(_))
      case _         => Failure(new Throwable(s"Invalid command $command"))

extension [T](seq: Seq[Try[T]])
  def sequence: Try[Seq[T]] =
    seq.foldRight(Try(Seq.empty)): (item, acc) =>
      for
        a <- item
        as <- acc
      yield a +: as

extension [T](seq: Seq[T])
  def combinationsWithRepetition(length: Int): Seq[Seq[T]] = {
    def loop(
        elements: Seq[T],
        length: Int
    ): Seq[Seq[T]] = {
      if (length == 0) Seq(Seq.empty)
      else {
        for {
          e <- elements
          rest <- loop(elements, length - 1)
        } yield e +: rest
      }
    }
    loop(seq, length)
  }

def readFile(file: String): Try[Instructions] =
  Using.resource(Source.fromResource(file)): source =>
    val input = source.getLines().mkString
    input.split(" ").toSeq.map(Instruction.fromString).sequence

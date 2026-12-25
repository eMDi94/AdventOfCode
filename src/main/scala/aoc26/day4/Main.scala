package aoc26.day4

import scala.util.Try
import scala.util.Failure
import scala.util.Success
import scala.util.Using
import scala.io.Source
import scala.annotation.tailrec

@main def part1(): Unit =
  val instructionsList = for
    incompleteBarcodes <- readFile("aoc26/day4/input.txt")
    results <- incompleteBarcodes.map(minimumSequence).sequence
  yield results

  instructionsList match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(instructions) =>
      val sum = instructions.map(_.size).sum
      println(s"The solution for part 1 is $sum")

@main def part2(): Unit =
  val instructionList = for
    incompleteBarcodes <- readFile("aoc26/day4/input.txt")
    singleBarcode = incompleteBarcodes.flatMap(identity)
    result <- minimumSequence(singleBarcode)
  yield result

  instructionList match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(instructionList) =>
      println(s"The solution for part2 is ${instructionList.size}")

def minimumSequence(barcode: IncompleteBarcode): Try[Instructions] =
  val instr = (1 to barcode.size).iterator
    .flatMap: subsequenceLenght =>
      @tailrec
      def constructSubsequence(
          currenInstructions: Instructions,
          currentIndex: Int
      ): Option[Instructions] =
        if (currentIndex == subsequenceLenght) then Some(currenInstructions)
        else
          val colors = (currentIndex until barcode.size by subsequenceLenght)
            .map(barcode(_))
            .filter(_.isDefined)
            .distinct
            .toList

          val newColor = if (colors.size <= 1) then
            colors.headOption.flatMap(identity).orElse(Some(Color.Red))
          else None

          newColor match
            case Some(color) =>
              val newInstructions = currenInstructions :+ color
              constructSubsequence(newInstructions, currentIndex + 1)
            case None => None

      constructSubsequence(List.empty, 0)
    .take(1)
    .toSeq
    .headOption

  instr.fold(
    Failure(new Throwable(s"Cannot find a a valid subsequence for $barcode"))
  )(Success(_))

enum Color(val id: Char):
  case Red extends Color('r')
  case Orange extends Color('o')
  case Yellow extends Color('y')
  case Green extends Color('g')
  case Blue extends Color('b')
  case Violet extends Color('v')

object Color:
  def fromId(id: Char): Try[Color] =
    (Color.values
      .collectFirst:
        case c if c.id == id => c
      )
      .fold(Failure(new Throwable(s"Invalid id $id for color")))(Success(_))

type Instructions = Seq[Color]
type IncompleteBarcode = Seq[Option[Color]]

def readFile(file: String): Try[Seq[IncompleteBarcode]] =
  Using.resource(Source.fromResource(file)): source =>
    val lines = source.getLines()

    lines
      .map(line => line.map(parseColorWithWildcard).sequence)
      .toSeq
      .sequence

def parseColorWithWildcard(id: Char): Try[Option[Color]] =
  id match
    case '?' => Success(None)
    case _   => Color.fromId(id).map(Some(_))

extension [T](seq: Seq[Try[T]])
  def sequence: Try[Seq[T]] = seq.foldRight(Try(List.empty)): (item, acc) =>
    for
      a <- item
      as <- acc
    yield a :: as

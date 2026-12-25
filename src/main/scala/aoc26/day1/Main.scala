package aoc26.day1

import scala.io.Source
import scala.util.Try
import scala.util.Success
import scala.util.Failure
import scala.annotation.tailrec
import scala.util.Using

@main def part1(): Unit =
  val board = IdBoard.fromFile("aoc26/day1/input.txt")

  board match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(board) =>
      val mul = board.multiply(3)(_.sortBy(_._2).reverse)
      println(s"The result for part 1 is $mul")

@main def part2(): Unit =
  val board = IdBoard.fromFile("aoc26/day1/input.txt")

  board match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(board) =>
      val mul = board.multiply(3)(_.sortBy(_._2))
      println(s"The result for part2 is $mul")

case class IdBoard(table: Map[Long, Long]):
  def readId(id: Long): IdBoard =
    val currentScore = table.getOrElse(id, 0L) + 1
    val newTable = table + (id -> currentScore)

    IdBoard(newTable)

  def multiply(size: Int)(
      sortingFunction: Seq[(Long, Long)] => Seq[(Long, Long)]
  ): Long =
    sortingFunction(table.toSeq).take(size).map(_._1).reduce(_ * _)

object IdBoard:
  def empty: IdBoard = IdBoard(Map.empty)

  def fromFile(file: String): Try[IdBoard] =
    Using.resource(Source.fromResource(file)): source =>
      val lines = source.getLines()

      @tailrec
      def loop(board: IdBoard): Try[IdBoard] =
        if (!lines.hasNext) Success(board)
        else
          val line = lines.next()
          line.toLongOption match
            case Some(id) =>
              val newScorer = board.readId(id)
              loop(newScorer)
            case None =>
              Failure(
                new Throwable(s"Element $line cannot be parsed in a long")
              )

      loop(empty)

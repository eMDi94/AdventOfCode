package aoc26.day2

import scala.io.Source
import scala.util.Using
import scala.annotation.tailrec
import scala.util.Try
import scala.util.Success
import scala.util.Failure

@main def part1(): Unit =
  val travel = Travel(waypointsOrder.toList)

  readInstructions("aoc26/day2/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(instructions) =>
      val result = travel.followInstructions(instructions, Waypoint.Red)
      println(s"The result for part 1 is $result")

@main def part2(): Unit =
  val travel = Travel(waypointsOrder.toList)

  val result = for
    instructions <- readInstructions("aoc26/day2/input.txt")
    result <- travel.followLongestInstructions(instructions, Waypoint.Red)
  yield result

  result match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(sum) =>
      println(s"The result for part 2 is $sum")

case class Travel(waypointsOrder: List[Waypoint]):

  private val longestPathsMap: Map[Waypoint, List[Waypoint]] =
    (waypointsOrder.zipWithIndex
      .map: (waypoint, index) =>
        val (init, tail) =
          waypointsOrder.splitAt((index + 1) % waypointsOrder.size)
        val order = init.reverse ++ tail.reverse
        (waypoint, order)
      )
      .toMap

  def followInstructions(
      instructions: List[Waypoint],
      startingPoint: Waypoint
  ): Long =
    (instructions
      .foldLeft((0L, startingPoint)): (acc, instruction) =>
        val (sum, currentWaypoint) = acc
        val steps = stepsBetween(currentWaypoint, instruction)
        (sum + steps, instruction)
      )
      ._1

  def followLongestInstructions(
      instructions: List[Waypoint],
      startingPoint: Waypoint
  ): Try[Long] =

    @tailrec
    def loop(acc: (Long, Waypoint), instructions: List[Waypoint]): Try[Long] =
      val (sum, currentWaypoint) = acc
      instructions match
        case Nil => Success(acc._1)
        case _   =>
          val search = for
            searchOrder <- longestPathsMap
              .get(currentWaypoint)
              .fold(
                Failure(
                  new Throwable(s"Missing order for waypoint $currentWaypoint")
                )
              )(
                Success(_)
              )
            result <- instructions.removeAny(searchOrder)
          yield result

          search match
            case Failure(exception)                      => Failure(exception)
            case Success((newWaypoint, newInstructions)) =>
              val steps = stepsBetween(currentWaypoint, newWaypoint)
              loop((sum + steps, newWaypoint), newInstructions)

    loop((0, startingPoint), instructions)

  private def stepsBetween(start: Waypoint, end: Waypoint): Long =
    (findWaypointIndex(start), findWaypointIndex(end)) match
      case (startIndex, endIndex) if startIndex < endIndex =>
        endIndex - startIndex
      case (startIndex, endIndex) =>
        waypointsOrder.size + endIndex - startIndex

  private def findWaypointIndex(waypoint: Waypoint): Int =
    waypointsOrder.indexOf(waypoint)

val waypointsOrder = Array(
  Waypoint.Red,
  Waypoint.Orange,
  Waypoint.Yellow,
  Waypoint.Green,
  Waypoint.Blue,
  Waypoint.Violet
)

enum Waypoint(val id: String):
  case Red extends Waypoint("r")
  case Orange extends Waypoint("o")
  case Yellow extends Waypoint("y")
  case Green extends Waypoint("g")
  case Blue extends Waypoint("b")
  case Violet extends Waypoint("v")

object Waypoint:
  def fromId(id: String): Option[Waypoint] =
    Waypoint.values.collectFirst:
      case w if w.id == id => w

def readInstructions(file: String): Try[List[Waypoint]] =
  Using.resource(Source.fromResource(file)): source =>
    val chars = source.iter

    @tailrec
    def loop(acc: List[Waypoint]): Try[List[Waypoint]] =
      if (!chars.hasNext) then Success(acc)
      else
        val char = chars.next()
        Waypoint.fromId(char.toString) match
          case Some(waypoint) =>
            loop(acc :+ waypoint)
          case None =>
            Failure(new Throwable(s"Cannot parse char $char"))

    loop(List.empty)

extension [T](list: List[T])
  @tailrec
  def removeAny(items: List[T]): Try[(T, List[T])] =
    items match
      case head :: _ if list.contains(head) => Success((head, dropFirst(head)))
      case _ :: tail                        => removeAny(tail)
      case Nil => Failure(new Throwable("No items found in the list"))

  def dropFirst(item: T): List[T] =
    list match
      case `item` :: tail => tail
      case head :: tail   => head :: tail.dropFirst(item)
      case Nil            => List.empty

package aoc26.day12

import aoc26.day12.Room.space
import scala.annotation.tailrec
import scala.collection.mutable
import scala.util.Using
import scala.io.Source
import scala.util.Try
import scala.util.Success
import scala.util.Failure

@main def part1(): Unit =
  parseFile("aoc26/day12/input.txt") match
    case Failure(exception) =>
      println(exception.getMessage())
    case Success(workshop) =>
      workshop.fewestSteps(expansions = 8) match
        case Some(steps) => println(s"The result of part 1 is ${steps}")
        case None        => println("The receiving department is unreachable")

case class Workshop(rooms: Seq[Room]):
  /** Relies on a property of the input: a room deployed recursively connects
    * the same sides as in mundane mode, and only through the middle room of
    * each side. So at every level a room is fully described by its door
    * distances.
    */
  def fewestSteps(expansions: Int): Option[Long] =
    val mundane = rooms.map(room => (room.id, room.doorDistances)).toMap
    val deployed = (0 to expansions).foldLeft(mundane): (distances, _) =>
      rooms
        .map(room => (room.id, room.recursiveDoorDistances(distances)))
        .toMap
    deployed('T')(Door.West)(Door.East)

/** Steps between each pair of doors, indexed by `Door`; None if walled off. */
type DoorDistances = Vector[Vector[Option[Long]]]

object Door:
  val North = 0
  val East = 1
  val South = 2
  val West = 3
  val all: Range = North to West

  val steps: Vector[Point] =
    Vector(Point(0, -1), Point(1, 0), Point(0, 1), Point(-1, 0))

  def opposite(door: Int): Int = (door + 2) % all.size

case class Room(
    id: RoomId,
    mundaneSeats: Vector[Seat],
    recursiveSeats: Vector[Seat],
    rows: Int,
    cols: Int
):
  lazy val spacesOnBorders: Set[Point] =
    borderIndexes.filter(this(_) == space)

  /** Steps between each pair of doors, indexed by `Door`; None if walled off.
    */
  lazy val doorDistances: DoorDistances =
    val doors = Vector(
      spacesOnBorders.find(_.y == 0),
      spacesOnBorders.find(_.x == cols - 1),
      spacesOnBorders.find(_.y == rows - 1),
      spacesOnBorders.find(_.x == 0)
    )
    doors.map: from =>
      val distances = from.toSeq
        .flatMap(mundaneDistanceFrom)
        .map(c => (c.end, c.distance))
        .toMap
      doors.map(_.flatMap(distances.get))

  def apply(row: Int, col: Int): Seat = mundaneSeats(row * cols + col)
  def apply(index: Point): Seat = this(index.y, index.x)

  def recursiveElement(row: Int, col: Int): Seat = recursiveSeats(
    row * cols + col
  )
  def recursiveElement(point: Point): Seat = recursiveElement(point.y, point.x)

  def mundaneDistanceFrom(start: Point): Seq[RoomConnection] =
    @tailrec
    def loop(
        frontier: Set[Point],
        seen: Set[Point],
        searched: Set[Point],
        depth: Long,
        distances: Map[Point, Long]
    ): Map[Point, Long] =
      if frontier.isEmpty || searched.isEmpty then distances
      else
        val found = frontier.filter(searched.contains)
        val newFrontier =
          frontier
            .flatMap(_.availableCardinalNeighbours)
            .filter(this(_) == space) -- seen -- found
        val foundDistances = found.zip(Seq.fill(found.size)(depth)).toMap
        loop(
          newFrontier,
          seen ++ newFrontier,
          searched -- found,
          depth + 1,
          distances ++ foundDistances
        )

    loop(Set(start), Set(start), spacesOnBorders - start, 0, Map.empty)
      .map(kv => RoomConnection(this, start, kv._1, kv._2))
      .toSeq

  /** Door distances in recursive mode, given those of the rooms it contains. */
  def recursiveDoorDistances(
      contents: Map[RoomId, DoorDistances]
  ): DoorDistances =
    val middles = Vector(
      Point(cols / 2, 0),
      Point(cols - 1, rows / 2),
      Point(cols / 2, rows - 1),
      Point(0, rows / 2)
    )

    def moves(point: Point, door: Int): Seq[((Point, Int), Long)] =
      val inside = contents(recursiveElement(point))(door).zipWithIndex.collect:
        case (Some(cost), other) if other != door => ((point, other), cost)
      val next = point + Door.steps(door)
      if next.inBounds then inside :+ ((next, Door.opposite(door)), 1L)
      else inside

    def distancesFrom(start: (Point, Int)): collection.Map[(Point, Int), Long] =
      val distances = mutable.Map(start -> 0L)
      val queue = mutable.PriorityQueue((0L, start))(using
        Ordering.by[(Long, (Point, Int)), Long](_._1).reverse
      )
      while queue.nonEmpty do
        val (distance, state) = queue.dequeue()
        if distance == distances(state) then
          moves(state._1, state._2).foreach: (next, cost) =>
            val candidate = distance + cost
            if distances.get(next).forall(candidate < _) then
              distances(next) = candidate
              queue.enqueue((candidate, next))
      distances

    val doors = middles.zip(Door.all)
    doors.map: from =>
      val distances = distancesFrom(from)
      doors.map(distances.get)

  private lazy val borderIndexes: Set[Point] =
    val horizontals =
      (0 until cols).flatMap(col => Seq(Point(col, 0), Point(col, rows - 1)))
    val verticals =
      (0 until rows).flatMap(row => Seq(Point(0, row), Point(cols - 1, row)))
    (horizontals ++ verticals).toSet

  extension (point: Point)
    def inBounds: Boolean =
      point.x >= 0 && point.x < cols && point.y >= 0 && point.y < rows

    def availableCardinalNeighbours: Set[Point] =
      point.cardinalNeighbours.filter(_.inBounds)

object Room:
  val space: Seat = '.'
  val wall: Seat = '#'

type Seat = Char
type Connections = Map[Point, Map[Point, Long]]
type RoomId = Char
case class RoomConnection(room: Room, start: Point, end: Point, distance: Long)

case class Point(x: Int, y: Int):
  def +(other: Point): Point = Point(x + other.x, y + other.y)

  def cardinalNeighbours: Set[Point] =
    Set(Point(0, -1), Point(1, 0), Point(0, 1), Point(-1, 0)).map(_ + this)

def parseFile(file: String): Try[Workshop] =
  Using.resource(Source.fromResource(file)): source =>
    val content = source.getLines().mkString("\n")
    content.split("\n\n\n").toSeq.map(parseRoom).sequence.map(Workshop(_))

def parseRoom(content: String): Try[Room] =
  content match
    case s"Room \"$roomId\":\n\n$recursive\n\n$mundane" =>
      val recursiveMode = recursive.strip().split("\n")
      val rows = recursiveMode.size
      val cols = recursiveMode.head.size
      val recursiveModeContent = recursiveMode.flatMap(_.toCharArray()).toVector
      val mundaneModeContent =
        mundane.split("\n").flatMap(_.toCharArray()).toVector

      Success(
        Room(roomId.head, mundaneModeContent, recursiveModeContent, rows, cols)
      )
    case _ => Failure(new Throwable("Cannot parse a room"))

extension [T](seq: Seq[Try[T]])
  def sequence: Try[Seq[T]] =
    seq.foldRight(Try(Seq.empty)): (item, acc) =>
      for
        a <- item
        as <- acc
      yield a +: as
